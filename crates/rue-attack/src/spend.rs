//! What a program's output means as the conditions of a spend: whether the chain would accept
//! them for a coin with the puzzle's hash, and what they say about that coin.
//!
//! The rules follow `chia-consensus` (`conditions.rs`, `sanitize_int.rs`, `opcodes.rs`) as it
//! validates a block, not as the mempool does: an unknown opcode is ignored, and arguments after
//! the ones that a condition takes are too. Only what one spend says on its own is judged. What
//! depends on the rest of the bundle or on the chain (an announcement that's asserted, a time
//! lock, the signatures themselves, whether the amounts add up over all spends) is taken to hold.

use sha2::{Digest, Sha256};

use crate::{Value, value::int_bytes};

pub const REMARK: u8 = 1;
pub const AGG_SIG_PARENT: u8 = 43;
pub const AGG_SIG_ME: u8 = 50;
pub const CREATE_COIN: u8 = 51;
pub const RESERVE_FEE: u8 = 52;
pub const CREATE_COIN_ANNOUNCEMENT: u8 = 60;
pub const ASSERT_COIN_ANNOUNCEMENT: u8 = 61;
pub const CREATE_PUZZLE_ANNOUNCEMENT: u8 = 62;
pub const ASSERT_PUZZLE_ANNOUNCEMENT: u8 = 63;
pub const ASSERT_CONCURRENT_SPEND: u8 = 64;
pub const ASSERT_CONCURRENT_PUZZLE: u8 = 65;
pub const SEND_MESSAGE: u8 = 66;
pub const RECEIVE_MESSAGE: u8 = 67;
pub const ASSERT_MY_COIN_ID: u8 = 70;
pub const ASSERT_MY_PARENT_ID: u8 = 71;
pub const ASSERT_MY_PUZZLE_HASH: u8 = 72;
pub const ASSERT_MY_AMOUNT: u8 = 73;
pub const ASSERT_MY_BIRTH_SECONDS: u8 = 74;
pub const ASSERT_MY_BIRTH_HEIGHT: u8 = 75;
pub const ASSERT_EPHEMERAL: u8 = 76;
pub const ASSERT_SECONDS_RELATIVE: u8 = 80;
pub const ASSERT_BEFORE_HEIGHT_ABSOLUTE: u8 = 87;

/// The longest message of a signature or an announcement.
const MAX_MESSAGE: usize = 1024;

/// How many atoms of each kind are tried as the parts of an asserted coin id.
const ID_CANDIDATES: usize = 24;

/// A signature that a spend needs: an `AggSig*` condition.
#[derive(Debug, Clone, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct Signature {
    pub opcode: u8,
    pub public_key: Vec<u8>,
    pub message: Vec<u8>,
}

/// What a spend asserts about the coin that it spends. Two spends can be of the same coin only if
/// what they assert agrees.
#[derive(Debug, Clone, Default, PartialEq, Eq, Hash)]
pub struct CoinFacts {
    pub coin_id: Option<Vec<u8>>,
    pub parent_id: Option<Vec<u8>>,
    pub amount: Option<u64>,
}

impl CoinFacts {
    /// Whether one coin can be what both describe.
    pub fn agrees_with(&self, other: &Self) -> bool {
        fn agree<T: PartialEq>(a: Option<&T>, b: Option<&T>) -> bool {
            match (a, b) {
                (Some(a), Some(b)) => a == b,
                _ => true,
            }
        }
        agree(self.coin_id.as_ref(), other.coin_id.as_ref())
            && agree(self.parent_id.as_ref(), other.parent_id.as_ref())
            && agree(self.amount.as_ref(), other.amount.as_ref())
    }
}

/// An output that the chain would accept as the conditions of a spend.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Spend {
    /// The signatures that it needs, sorted.
    pub signatures: Vec<Signature>,
    /// Every other condition with an opcode that the chain knows, except `Remark`, sorted: what
    /// the spend does and asserts.
    pub effects: Vec<Value>,
    /// The sum of the amounts of the coins that it creates.
    pub created: u128,
    pub facts: CoinFacts,
}

/// An unsigned integer the way the chain reads one (`sanitize_uint`).
enum Uint {
    Ok(u64),
    Negative,
    TooLarge,
}

fn uint(value: &Value, max_len: usize) -> Result<Uint, &'static str> {
    let Some(bytes) = value.as_atom() else {
        return Err("a number is a pair");
    };
    if bytes.is_empty() {
        return Ok(Uint::Ok(0));
    }
    if bytes[0] & 0x80 != 0 {
        return Ok(Uint::Negative);
    }
    // Zero is the empty atom, and a leading zero is only allowed where the next byte would
    // make the number negative without it
    if bytes == [0] || (bytes.len() > 1 && bytes[0] == 0 && bytes[1] & 0x80 == 0) {
        return Err("a number has leading zeros");
    }
    let limit = if bytes[0] == 0 { max_len + 1 } else { max_len };
    if bytes.len() > limit {
        return Ok(Uint::TooLarge);
    }
    Ok(Uint::Ok(
        bytes
            .iter()
            .fold(0, |number, &byte| (number << 8) | u64::from(byte)),
    ))
}

/// An amount, which is neither negative nor more than 64 bits.
fn amount(value: &Value) -> Result<u64, &'static str> {
    match uint(value, 8)? {
        Uint::Ok(amount) => Ok(amount),
        Uint::Negative => Err("an amount is negative"),
        Uint::TooLarge => Err("an amount is too large"),
    }
}

fn sized<'a>(value: &'a Value, len: usize, what: &'static str) -> Result<&'a [u8], &'static str> {
    match value.as_atom() {
        Some(bytes) if bytes.len() == len => Ok(bytes),
        _ => Err(what),
    }
}

fn message(value: &Value) -> Result<&[u8], &'static str> {
    match value.as_atom() {
        Some(bytes) if bytes.len() <= MAX_MESSAGE => Ok(bytes),
        _ => Err("a message is a pair or too long"),
    }
}

/// Sets what's asserted about the coin, unless something else was asserted before.
fn assert_fact<T: PartialEq>(fact: &mut Option<T>, value: T) -> Result<(), &'static str> {
    match fact {
        Some(known) if *known != value => Err("two assertions about the coin disagree"),
        _ => {
            *fact = Some(value);
            Ok(())
        }
    }
}

/// The id of a coin.
pub fn coin_id(parent_id: &[u8], puzzle_hash: &[u8], amount: u64) -> Vec<u8> {
    let mut hasher = Sha256::new();
    hasher.update(parent_id);
    hasher.update(puzzle_hash);
    hasher.update(int_bytes(i128::from(amount)));
    hasher.finalize().to_vec()
}

/// Judges the output of the puzzle with the hash, or says why the chain would refuse it.
/// `context` is what the output was computed from (the arguments), where the parts of an
/// asserted coin id are looked for.
pub fn judge(
    output: &Value,
    puzzle_hash: &[u8; 32],
    context: &Value,
) -> Result<Spend, &'static str> {
    let (items, end) = output.items();
    if !end.is_nil() {
        return Err("the output isn't a list");
    }

    let mut spend = Spend {
        signatures: Vec::new(),
        effects: Vec::new(),
        created: 0,
        facts: CoinFacts::default(),
    };
    let mut coins: Vec<(&[u8], u64)> = Vec::new();

    for condition in items {
        let Value::Pair(opcode, arguments) = condition else {
            return Err("a condition isn't a list");
        };
        // An opcode that the chain doesn't know is ignored, whatever follows it
        let Some(&[opcode]) = opcode.as_atom() else {
            continue;
        };
        let (arguments, _) = arguments.items();
        let argument = |index: usize| {
            arguments
                .get(index)
                .copied()
                .ok_or("a condition has too few arguments")
        };

        match opcode {
            AGG_SIG_PARENT..=AGG_SIG_ME => {
                let public_key = sized(argument(0)?, 48, "a public key isn't 48 bytes")?;
                let message = message(argument(1)?)?;
                spend.signatures.push(Signature {
                    opcode,
                    public_key: public_key.to_vec(),
                    message: message.to_vec(),
                });
                continue;
            }
            CREATE_COIN => {
                let puzzle_hash = sized(argument(0)?, 32, "a puzzle hash isn't 32 bytes")?;
                let amount = amount(argument(1)?)?;
                if coins.contains(&(puzzle_hash, amount)) {
                    return Err("the same coin is created twice");
                }
                coins.push((puzzle_hash, amount));
                spend.created += u128::from(amount);
            }
            RESERVE_FEE => {
                amount(argument(0)?)?;
            }
            CREATE_COIN_ANNOUNCEMENT | CREATE_PUZZLE_ANNOUNCEMENT => {
                message(argument(0)?)?;
            }
            ASSERT_COIN_ANNOUNCEMENT
            | ASSERT_PUZZLE_ANNOUNCEMENT
            | ASSERT_CONCURRENT_SPEND
            | ASSERT_CONCURRENT_PUZZLE => {
                sized(argument(0)?, 32, "an asserted id isn't 32 bytes")?;
            }
            SEND_MESSAGE | RECEIVE_MESSAGE => {
                match uint(argument(0)?, 1)? {
                    Uint::Ok(mode) if mode < 64 => {}
                    _ => return Err("a message mode isn't six bits"),
                }
                message(argument(1)?)?;
            }
            ASSERT_MY_COIN_ID => {
                let id = sized(argument(0)?, 32, "an asserted id isn't 32 bytes")?;
                assert_fact(&mut spend.facts.coin_id, id.to_vec())?;
            }
            ASSERT_MY_PARENT_ID => {
                let id = sized(argument(0)?, 32, "an asserted id isn't 32 bytes")?;
                assert_fact(&mut spend.facts.parent_id, id.to_vec())?;
            }
            ASSERT_MY_PUZZLE_HASH => {
                let hash = sized(argument(0)?, 32, "an asserted id isn't 32 bytes")?;
                if hash != puzzle_hash {
                    return Err("another puzzle hash is asserted");
                }
            }
            ASSERT_MY_AMOUNT => {
                let amount = amount(argument(0)?)?;
                assert_fact(&mut spend.facts.amount, amount)?;
            }
            ASSERT_MY_BIRTH_SECONDS => {
                amount(argument(0)?)?;
            }
            ASSERT_MY_BIRTH_HEIGHT => match uint(argument(0)?, 4)? {
                Uint::Ok(_) => {}
                _ => return Err("a height is out of range"),
            },
            ASSERT_EPHEMERAL => {}
            ASSERT_SECONDS_RELATIVE..=ASSERT_BEFORE_HEIGHT_ABSOLUTE => {
                // 80 to 83 hold from a time on, so a negative one always holds and one that's
                // too large never does; 84 to 87 hold until a time, the other way around.
                // Seconds are 64 bits and heights 32.
                let max_len = if opcode % 4 < 2 { 8 } else { 4 };
                let from = opcode < 84;
                match uint(argument(0)?, max_len)? {
                    Uint::TooLarge if from => return Err("a time lock never opens"),
                    Uint::Negative if !from => return Err("a time lock has already closed"),
                    _ => {}
                }
            }
            // `Remark`, `Softfork`, and everything that the chain doesn't know
            _ => continue,
        }

        spend.effects.push(condition.clone());
    }

    resolve_coin_id(&mut spend.facts, puzzle_hash, context, output)?;

    spend.signatures.sort();
    spend.effects.sort();

    Ok(spend)
}

/// Looks for what an asserted coin id is the hash of, among the atoms of the arguments and of the
/// output: a parent id, a puzzle hash and an amount. A puzzle that computes its coin's id asserts
/// the amount by it as much as by `AssertMyAmount`, and one that computes it with another puzzle
/// hash than its own asserts an id that its coin can't have. An id that isn't found is taken to
/// be the coin's, as one from the solution is: the puzzle has no way to tell.
fn resolve_coin_id(
    facts: &mut CoinFacts,
    puzzle_hash: &[u8; 32],
    context: &Value,
    output: &Value,
) -> Result<(), &'static str> {
    let Some(id) = facts.coin_id.clone() else {
        return Ok(());
    };

    let mut hashes: Vec<&[u8]> = Vec::new();
    let mut amounts: Vec<u64> = Vec::new();
    for atom in context.atoms().into_iter().chain(output.atoms()) {
        if atom.len() == 32 {
            if !hashes.contains(&atom) && hashes.len() < ID_CANDIDATES {
                hashes.push(atom);
            }
        } else if let Ok(Uint::Ok(number)) = uint(&Value::atom(atom), 8)
            && !amounts.contains(&number)
            && amounts.len() < ID_CANDIDATES
        {
            amounts.push(number);
        }
    }
    if let Some(amount) = facts.amount
        && !amounts.contains(&amount)
    {
        amounts.push(amount);
    }

    // With the puzzle's own hash first, which is the only one that the coin can have
    for own in [true, false] {
        let candidates: Vec<&[u8]> = if own {
            vec![puzzle_hash.as_slice()]
        } else {
            hashes
                .iter()
                .copied()
                .filter(|hash| *hash != puzzle_hash.as_slice())
                .collect()
        };
        for &parent in &hashes {
            for &hash in &candidates {
                for &amount in &amounts {
                    if coin_id(parent, hash, amount) == id {
                        if !own {
                            return Err("the asserted coin id is of another puzzle hash");
                        }
                        assert_fact(&mut facts.parent_id, parent.to_vec())?;
                        assert_fact(&mut facts.amount, amount)?;
                        return Ok(());
                    }
                }
            }
        }
    }

    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    const HASH: [u8; 32] = [7; 32];

    fn condition(opcode: u8, arguments: impl IntoIterator<Item = Value>) -> Value {
        Value::list(std::iter::once(Value::int(i128::from(opcode))).chain(arguments))
    }

    fn judge_list(conditions: impl IntoIterator<Item = Value>) -> Result<Spend, &'static str> {
        judge(&Value::list(conditions), &HASH, &Value::nil())
    }

    #[test]
    fn a_created_coin_is_counted_and_a_remark_is_not_an_effect() {
        let spend = judge_list([
            condition(CREATE_COIN, [Value::atom([1; 32]), Value::int(300)]),
            condition(CREATE_COIN, [Value::atom([2; 32]), Value::int(5)]),
            condition(REMARK, [Value::int(9)]),
            condition(200, [Value::pair(Value::nil(), Value::nil())]),
        ])
        .unwrap();
        assert_eq!(spend.created, 305);
        assert_eq!(spend.effects.len(), 2);
    }

    #[test]
    fn amounts_are_read_like_the_chain_reads_them() {
        let coin =
            |amount: Value| judge_list([condition(CREATE_COIN, [Value::atom([1; 32]), amount])]);
        assert!(coin(Value::int(0)).is_ok());
        assert!(coin(Value::atom([0, 0x80])).is_ok());
        assert_eq!(coin(Value::int(-1)).unwrap_err(), "an amount is negative");
        assert_eq!(
            coin(Value::atom([0])).unwrap_err(),
            "a number has leading zeros"
        );
        assert_eq!(
            coin(Value::atom([0, 1])).unwrap_err(),
            "a number has leading zeros"
        );
        assert_eq!(
            coin(Value::atom([1; 9])).unwrap_err(),
            "an amount is too large"
        );
        assert_eq!(
            coin(Value::pair(Value::nil(), Value::nil())).unwrap_err(),
            "a number is a pair"
        );
    }

    #[test]
    fn what_is_asserted_about_the_coin_has_to_agree() {
        assert!(judge_list([condition(ASSERT_MY_PUZZLE_HASH, [Value::atom(HASH)])]).is_ok());
        assert_eq!(
            judge_list([condition(ASSERT_MY_PUZZLE_HASH, [Value::atom([8; 32])])]).unwrap_err(),
            "another puzzle hash is asserted"
        );
        assert_eq!(
            judge_list([
                condition(ASSERT_MY_AMOUNT, [Value::int(1)]),
                condition(ASSERT_MY_AMOUNT, [Value::int(2)]),
            ])
            .unwrap_err(),
            "two assertions about the coin disagree"
        );
    }

    #[test]
    fn an_asserted_coin_id_says_the_amount_that_it_was_hashed_with() {
        let parent = [3; 32];
        let context = Value::list([Value::atom(parent), Value::int(1000)]);
        let id = |hash: &[u8], amount| {
            Value::list([condition(
                ASSERT_MY_COIN_ID,
                [Value::atom(coin_id(&parent, hash, amount))],
            )])
        };

        let spend = judge(&id(&HASH, 1000), &HASH, &context).unwrap();
        assert_eq!(spend.facts.amount, Some(1000));
        assert_eq!(spend.facts.parent_id, Some(parent.to_vec()));

        // An id that can't be opened says nothing more
        let spend = judge(&id(&HASH, 999), &HASH, &context).unwrap();
        assert_eq!(spend.facts.amount, None);

        // One that's computed with another puzzle hash isn't this coin's
        let context = Value::list([Value::atom(parent), Value::int(1000), Value::atom([9; 32])]);
        assert_eq!(
            judge(&id(&[9; 32], 1000), &HASH, &context).unwrap_err(),
            "the asserted coin id is of another puzzle hash"
        );
    }

    #[test]
    fn the_same_coin_twice_and_a_list_that_does_not_end_are_refused() {
        let coin = || condition(CREATE_COIN, [Value::atom([1; 32]), Value::int(1)]);
        assert_eq!(
            judge_list([coin(), coin()]).unwrap_err(),
            "the same coin is created twice"
        );
        assert_eq!(
            judge(
                &Value::list_with_end([coin()], Value::int(1)),
                &HASH,
                &Value::nil()
            )
            .unwrap_err(),
            "the output isn't a list"
        );
        assert_eq!(
            judge_list([Value::int(51)]).unwrap_err(),
            "a condition isn't a list"
        );
    }

    #[test]
    fn facts_agree_unless_both_say_something_else() {
        let amount = |amount| CoinFacts {
            amount,
            ..CoinFacts::default()
        };
        assert!(amount(Some(1)).agrees_with(&amount(Some(1))));
        assert!(amount(Some(1)).agrees_with(&amount(None)));
        assert!(!amount(Some(1)).agrees_with(&amount(Some(2))));
    }
}
