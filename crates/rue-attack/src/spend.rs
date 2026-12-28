//! What a program's output means as the conditions of a spend: whether the chain would accept
//! them for a coin with the puzzle's hash, and what they say about that coin.
//!
//! The rules follow `chia-consensus` (`conditions.rs`, `messages.rs`, `sanitize_int.rs`,
//! `opcodes.rs`) as it validates a block, not as the mempool does: an unknown opcode is ignored,
//! and arguments after the ones that a condition takes are too. Only what one spend says on its
//! own is judged, which includes what it says twice: two time locks that leave no time between
//! them, or a coin that's asserted to be new and to have an age. What depends on the rest of the
//! bundle or on the chain (an announcement that's asserted, a message that's received, a time
//! lock that can open, the signatures themselves, whether the amounts add up over all spends) is
//! taken to hold.
//!
//! Three rules of the chain aren't followed in full, each of which refuses outputs that are
//! accepted here. Of the cost that a block has room for, only what a signature, a new coin and
//! a `Softfork` condition cost at least is counted, before and after the 3.0 hard fork: not
//! what the run cost, what an opcode of two bytes costs, or what that hard fork charges for
//! the spend and for every other condition. The message of an `AggSigUnsafe` isn't compared
//! with the network's signing domains. And the 1,024 announcements and messages that a spend
//! may have before that hard fork aren't counted.

use std::collections::HashMap;

use clvmr::Allocator;
use rue_lir::MAX_BLOCK_COST;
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
pub const SOFTFORK: u8 = 90;

/// The longest message of a signature or an announcement.
const MAX_MESSAGE: usize = 1024;

/// How many atoms of each kind are tried as the parts of an asserted coin id.
const ID_CANDIDATES: usize = 24;

/// What a signature and a new coin cost at least: the cost of a coin after the 3.0 hard fork,
/// which moved a quarter of it to the spend.
const AGG_SIG_COST: u64 = 1_200_000;
const CREATE_COIN_COST: u64 = 1_350_000;

/// How many answers [`Keys`] keeps.
const KEYS: usize = 4096;

/// Which atoms of 48 bytes are public keys that the chain accepts in an `AggSig*` condition: a
/// point of the curve, and not the one at infinity. Finding that out takes long next to the
/// rest of judging a spend, and a search sees the same few keys again and again, so the answers
/// are kept.
#[derive(Debug, Default)]
pub struct Keys {
    known: HashMap<Vec<u8>, bool>,
}

impl Keys {
    pub fn is_valid(&mut self, bytes: &[u8]) -> bool {
        if let Some(&valid) = self.known.get(bytes) {
            return valid;
        }
        // `clvmr` reads a point with the function that the chain reads a public key with
        let mut allocator = Allocator::new();
        let valid = allocator
            .new_atom(bytes)
            .ok()
            .and_then(|node| allocator.g1(node).ok())
            .is_some_and(|key| !key.is_inf());
        if self.known.len() < KEYS {
            self.known.insert(bytes.to_vec(), valid);
        }
        valid
    }
}

/// A signature that a spend needs: an `AggSig*` condition.
#[derive(Debug, Clone, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct Signature {
    pub opcode: u8,
    pub public_key: Vec<u8>,
    pub message: Vec<u8>,
}

/// What a spend asserts about the coin that it spends: everything that the chain compares with
/// the coin itself, and that stays the same for as long as the coin exists. Two spends can be of
/// the same coin only if what they assert agrees.
#[derive(Debug, Clone, Default, PartialEq, Eq, Hash)]
pub struct CoinFacts {
    pub coin_id: Option<Vec<u8>>,
    pub parent_id: Option<Vec<u8>>,
    pub amount: Option<u64>,
    /// The height of the block that created the coin (`AssertMyBirthHeight`).
    pub birth_height: Option<u32>,
    /// The timestamp of that block (`AssertMyBirthSeconds`).
    pub birth_seconds: Option<u64>,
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
        // Every field is named, so that one that's added can't be left out
        let Self {
            coin_id,
            parent_id,
            amount,
            birth_height,
            birth_seconds,
        } = self;
        agree(coin_id.as_ref(), other.coin_id.as_ref())
            && agree(parent_id.as_ref(), other.parent_id.as_ref())
            && agree(amount.as_ref(), other.amount.as_ref())
            && agree(birth_height.as_ref(), other.birth_height.as_ref())
            && agree(birth_seconds.as_ref(), other.birth_seconds.as_ref())
    }

    /// Takes over what the other says, where this says nothing.
    pub fn add(&mut self, other: Self) {
        let Self {
            coin_id,
            parent_id,
            amount,
            birth_height,
            birth_seconds,
        } = other;
        self.coin_id = self.coin_id.take().or(coin_id);
        self.parent_id = self.parent_id.take().or(parent_id);
        self.amount = self.amount.or(amount);
        self.birth_height = self.birth_height.or(birth_height);
        self.birth_seconds = self.birth_seconds.or(birth_seconds);
    }
}

/// An output that the chain would accept as the conditions of a spend.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Spend {
    /// The signatures that it needs, sorted.
    pub signatures: Vec<Signature>,
    /// Every other condition that means something to the chain, sorted: what the spend does and
    /// asserts. Each is the opcode and the arguments that the chain reads, so two conditions
    /// that only differ in what it ignores are the same effect. `Remark`, `Softfork` and an
    /// absolute time lock that always holds are no effect at all.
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

/// The time locks of a spend by what they count (`opcode % 4`): seconds or blocks, since the coin
/// was created or since the chain began.
#[derive(Debug, Default)]
struct Locks {
    /// The latest time that the spend must not come before (80 to 83).
    from: [Option<u64>; 4],
    /// The earliest time that the spend must come before (84 to 87).
    until: [Option<u64>; 4],
}

impl Locks {
    /// Whether the spend must come before a time and not before the same time or a later one,
    /// which the chain refuses whatever the time is.
    fn impossible(&self) -> bool {
        (0..4).any(|kind| match (self.from[kind], self.until[kind]) {
            (Some(from), Some(until)) => until <= from,
            // An absolute lock is also compared with where the chain began
            (None, Some(until)) => kind % 2 == 1 && until == 0,
            _ => false,
        })
    }
}

/// Judges the output of the puzzle with the hash, or says why the chain would refuse it.
/// `context` is what the output was computed from (the arguments), where the parts of an
/// asserted coin id are looked for.
pub fn judge(
    output: &Value,
    puzzle_hash: &[u8; 32],
    context: &Value,
    keys: &mut Keys,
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
    let mut fees: u64 = 0;
    let mut cost: u64 = 0;
    let mut locks = Locks::default();
    // Whether the coin is asserted to be created by the block that spends it, and whether
    // something is asserted that the chain only allows for a coin that isn't
    let mut ephemeral = false;
    let mut aged = false;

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

        // How many of the arguments the chain reads. The ones after them mean nothing
        let read = match opcode {
            AGG_SIG_PARENT..=AGG_SIG_ME => {
                let public_key = sized(argument(0)?, 48, "a public key isn't 48 bytes")?;
                let message = message(argument(1)?)?;
                if !keys.is_valid(public_key) {
                    return Err("a public key isn't a point of the curve");
                }
                cost = cost.saturating_add(AGG_SIG_COST);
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
                cost = cost.saturating_add(CREATE_COIN_COST);
                // The memos are for whoever watches the chain, and are kept as they are
                if arguments.get(2).is_some_and(|memos| !memos.is_nil()) {
                    3
                } else {
                    2
                }
            }
            RESERVE_FEE => {
                fees = fees
                    .checked_add(amount(argument(0)?)?)
                    .ok_or("the reserved fees are too large")?;
                1
            }
            CREATE_COIN_ANNOUNCEMENT | CREATE_PUZZLE_ANNOUNCEMENT => {
                message(argument(0)?)?;
                1
            }
            ASSERT_COIN_ANNOUNCEMENT
            | ASSERT_PUZZLE_ANNOUNCEMENT
            | ASSERT_CONCURRENT_SPEND
            | ASSERT_CONCURRENT_PUZZLE => {
                sized(argument(0)?, 32, "an asserted id isn't 32 bytes")?;
                1
            }
            SEND_MESSAGE | RECEIVE_MESSAGE => {
                let mode = match uint(argument(0)?, 1)? {
                    Uint::Ok(mode) if mode < 64 => mode,
                    _ => return Err("a message mode isn't six bits"),
                };
                message(argument(1)?)?;
                // The mode says how each side is named: the sender in its high three bits and
                // the receiver in its low three. A condition names the other side, by a coin id
                // if all three bits are set, and else by the parent id, the puzzle hash and the
                // amount that the bits stand for, in that order
                let other = if opcode == SEND_MESSAGE {
                    mode & 7
                } else {
                    mode >> 3
                };
                let named = "a message names a coin by what isn't 32 bytes";
                let mut read = 2;
                if other == 7 {
                    sized(argument(read)?, 32, named)?;
                    read += 1;
                } else {
                    for bit in [4, 2] {
                        if other & bit != 0 {
                            sized(argument(read)?, 32, named)?;
                            read += 1;
                        }
                    }
                    if other & 1 != 0 {
                        amount(argument(read)?)?;
                        read += 1;
                    }
                }
                read
            }
            ASSERT_MY_COIN_ID => {
                let id = sized(argument(0)?, 32, "an asserted id isn't 32 bytes")?;
                assert_fact(&mut spend.facts.coin_id, id.to_vec())?;
                1
            }
            ASSERT_MY_PARENT_ID => {
                let id = sized(argument(0)?, 32, "an asserted id isn't 32 bytes")?;
                assert_fact(&mut spend.facts.parent_id, id.to_vec())?;
                1
            }
            ASSERT_MY_PUZZLE_HASH => {
                let hash = sized(argument(0)?, 32, "an asserted id isn't 32 bytes")?;
                if hash != puzzle_hash {
                    return Err("another puzzle hash is asserted");
                }
                1
            }
            ASSERT_MY_AMOUNT => {
                let amount = amount(argument(0)?)?;
                assert_fact(&mut spend.facts.amount, amount)?;
                1
            }
            ASSERT_MY_BIRTH_SECONDS => {
                let seconds = amount(argument(0)?)?;
                assert_fact(&mut spend.facts.birth_seconds, seconds)?;
                aged = true;
                1
            }
            ASSERT_MY_BIRTH_HEIGHT => {
                let Uint::Ok(height) = uint(argument(0)?, 4)? else {
                    return Err("a height is out of range");
                };
                let height = u32::try_from(height).map_err(|_| "a height is out of range")?;
                assert_fact(&mut spend.facts.birth_height, height)?;
                aged = true;
                1
            }
            ASSERT_EPHEMERAL => {
                ephemeral = true;
                0
            }
            ASSERT_SECONDS_RELATIVE..=ASSERT_BEFORE_HEIGHT_ABSOLUTE => {
                // 80 to 83 hold from a time on, so a negative one always holds and one that's
                // too large never does; 84 to 87 hold until a time, the other way around.
                // Seconds are 64 bits and heights 32.
                let kind = usize::from(opcode % 4);
                let max_len = if kind < 2 { 8 } else { 4 };
                let from = opcode < 84;
                let relative = kind % 2 == 0;
                match (uint(argument(0)?, max_len)?, from) {
                    (Uint::TooLarge, true) => return Err("a time lock never opens"),
                    (Uint::Negative, false) => return Err("a time lock has already closed"),
                    (Uint::Ok(time), true) => {
                        locks.from[kind] = Some(locks.from[kind].map_or(time, |at| at.max(time)));
                    }
                    (Uint::Ok(time), false) => {
                        locks.until[kind] = Some(locks.until[kind].map_or(time, |at| at.min(time)));
                    }
                    // One that always holds says nothing, except that a relative one is still
                    // only allowed for a coin with an age
                    _ if relative => {
                        aged = true;
                        spend.effects.push(Value::list([Value::atom([opcode])]));
                        continue;
                    }
                    _ => continue,
                }
                aged |= relative;
                1
            }
            SOFTFORK => {
                // It says what it costs, in units of 10,000, and nothing else of it is read
                let Uint::Ok(units) = uint(argument(0)?, 4)? else {
                    return Err("a softfork cost is out of range");
                };
                cost = cost.saturating_add(units * 10_000);
                continue;
            }
            // `Remark`, and everything that the chain doesn't know
            _ => continue,
        };

        spend
            .effects
            .push(Value::list(std::iter::once(Value::atom([opcode])).chain(
                arguments[..read].iter().map(|&argument| argument.clone()),
            )));
    }

    if cost > MAX_BLOCK_COST {
        return Err("the conditions cost more than a block");
    }
    if locks.impossible() {
        return Err("two time locks leave no time for the spend");
    }
    if ephemeral && aged {
        return Err("a coin that's created by the same block has no age");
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
        judge(
            &Value::list(conditions),
            &HASH,
            &Value::nil(),
            &mut Keys::default(),
        )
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

        let spend = judge(&id(&HASH, 1000), &HASH, &context, &mut Keys::default()).unwrap();
        assert_eq!(spend.facts.amount, Some(1000));
        assert_eq!(spend.facts.parent_id, Some(parent.to_vec()));

        // An id that can't be opened says nothing more
        let spend = judge(&id(&HASH, 999), &HASH, &context, &mut Keys::default()).unwrap();
        assert_eq!(spend.facts.amount, None);

        // One that's computed with another puzzle hash isn't this coin's
        let context = Value::list([Value::atom(parent), Value::int(1000), Value::atom([9; 32])]);
        assert_eq!(
            judge(&id(&[9; 32], 1000), &HASH, &context, &mut Keys::default()).unwrap_err(),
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
                &Value::nil(),
                &mut Keys::default()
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

    #[test]
    fn a_coin_has_one_birth() {
        let born = |opcode, at| {
            judge_list([condition(opcode, [Value::int(at)])])
                .unwrap()
                .facts
        };

        let early = born(ASSERT_MY_BIRTH_HEIGHT, 5);
        assert_eq!(early.birth_height, Some(5));
        assert!(!early.agrees_with(&born(ASSERT_MY_BIRTH_HEIGHT, 6)));
        assert!(early.agrees_with(&born(ASSERT_MY_BIRTH_HEIGHT, 5)));
        // A height and a time are two things
        assert!(early.agrees_with(&born(ASSERT_MY_BIRTH_SECONDS, 6)));
        assert!(!born(ASSERT_MY_BIRTH_SECONDS, 5).agrees_with(&born(ASSERT_MY_BIRTH_SECONDS, 6)));

        for opcode in [ASSERT_MY_BIRTH_HEIGHT, ASSERT_MY_BIRTH_SECONDS] {
            assert_eq!(
                judge_list([
                    condition(opcode, [Value::int(5)]),
                    condition(opcode, [Value::int(6)]),
                ])
                .unwrap_err(),
                "two assertions about the coin disagree"
            );
        }

        // What one says and the other doesn't is taken over
        let mut facts = early;
        facts.add(CoinFacts {
            amount: Some(7),
            birth_height: Some(9),
            ..CoinFacts::default()
        });
        assert_eq!(facts.amount, Some(7));
        assert_eq!(facts.birth_height, Some(5));
    }

    #[test]
    fn a_public_key_is_a_point_that_is_not_at_infinity() {
        let sign = |key: Vec<u8>| {
            judge_list([condition(AGG_SIG_ME, [Value::atom(key), Value::nil()])])
                .map(|spend| spend.signatures.len())
        };
        let key = crate::public_keys(1, 1).remove(0);
        assert_eq!(sign(key.clone()), Ok(1));
        assert_eq!(
            sign(vec![0x55; 48]).unwrap_err(),
            "a public key isn't a point of the curve"
        );
        let mut infinity = vec![0; 48];
        infinity[0] = 0xc0;
        assert_eq!(
            sign(infinity).unwrap_err(),
            "a public key isn't a point of the curve"
        );
        assert_eq!(
            sign(vec![1; 47]).unwrap_err(),
            "a public key isn't 48 bytes"
        );

        // An answer that's kept is the same answer
        let mut keys = Keys::default();
        assert!(keys.is_valid(&key));
        assert!(keys.is_valid(&key));
        assert!(!keys.is_valid(&[0x55; 48]));
        assert!(!keys.is_valid(&[0x55; 48]));
    }

    #[test]
    fn a_message_names_the_other_coin_the_way_its_mode_says() {
        let id = || Value::atom([4; 32]);
        let message = |opcode, mode, named: Vec<Value>| {
            judge_list([condition(
                opcode,
                [Value::int(mode), Value::atom(*b"hi")]
                    .into_iter()
                    .chain(named),
            )])
            .map(|spend| spend.effects)
        };

        // A sender names the receiver by the low three bits, a receiver the sender by the high
        assert!(message(SEND_MESSAGE, 0b000_111, vec![id()]).is_ok());
        assert!(message(RECEIVE_MESSAGE, 0b111_000, vec![id()]).is_ok());
        assert!(message(SEND_MESSAGE, 0b111_000, vec![]).is_ok());
        assert!(message(RECEIVE_MESSAGE, 0b000_111, vec![]).is_ok());
        assert_eq!(
            message(SEND_MESSAGE, 0b000_111, vec![]).unwrap_err(),
            "a condition has too few arguments"
        );
        assert_eq!(
            message(SEND_MESSAGE, 0b000_111, vec![Value::atom([4; 33])]).unwrap_err(),
            "a message names a coin by what isn't 32 bytes"
        );
        // A parent, a puzzle hash and an amount, of which the mode asks for some
        assert!(message(SEND_MESSAGE, 0b000_101, vec![id(), Value::int(5)]).is_ok());
        assert!(message(SEND_MESSAGE, 0b000_110, vec![id(), id()]).is_ok());
        assert!(message(SEND_MESSAGE, 0b000_001, vec![Value::int(5)]).is_ok());
        assert_eq!(
            message(SEND_MESSAGE, 0b000_101, vec![Value::int(5), id()]).unwrap_err(),
            "a message names a coin by what isn't 32 bytes"
        );
        assert_eq!(
            message(SEND_MESSAGE, 0b000_011, vec![id(), Value::int(-5)]).unwrap_err(),
            "an amount is negative"
        );
        assert_eq!(
            message(SEND_MESSAGE, 0b000_110, vec![id()]).unwrap_err(),
            "a condition has too few arguments"
        );

        // What follows the names isn't read
        assert_eq!(
            message(SEND_MESSAGE, 0b000_001, vec![Value::int(5), Value::int(6)]),
            message(SEND_MESSAGE, 0b000_001, vec![Value::int(5), Value::int(7)])
        );
    }

    #[test]
    fn the_conditions_cost_what_a_block_has_room_for() {
        let softfork = |arguments: Vec<Value>| judge_list([condition(SOFTFORK, arguments)]);
        // It's no effect, whatever follows the cost
        assert!(
            softfork(vec![Value::int(1), Value::int(2)])
                .unwrap()
                .effects
                .is_empty()
        );
        // A block has room for a cost of 11,000,000,000, and a softfork condition says its own
        // in units of 10,000
        assert!(softfork(vec![Value::int(1_100_000)]).is_ok());
        assert_eq!(
            softfork(vec![Value::int(1_100_001)]).unwrap_err(),
            "the conditions cost more than a block"
        );
        // A signature and a new coin cost too
        let key = crate::public_keys(1, 1).remove(0);
        for other in [
            condition(AGG_SIG_ME, [Value::atom(key), Value::nil()]),
            condition(CREATE_COIN, [Value::atom([1; 32]), Value::int(1)]),
            condition(SOFTFORK, [Value::int(1)]),
        ] {
            assert_eq!(
                judge_list([condition(SOFTFORK, [Value::int(1_100_000)]), other]).unwrap_err(),
                "the conditions cost more than a block"
            );
        }
        assert!(
            judge_list([
                condition(SOFTFORK, [Value::int(1_100_000)]),
                condition(ASSERT_MY_AMOUNT, [Value::int(1)]),
            ])
            .is_ok()
        );
        assert_eq!(
            softfork(vec![]).unwrap_err(),
            "a condition has too few arguments"
        );
        for cost in [Value::int(-1), Value::int(0x1_0000_0000)] {
            assert_eq!(
                softfork(vec![cost]).unwrap_err(),
                "a softfork cost is out of range"
            );
        }
    }

    #[test]
    fn time_locks_that_leave_no_time_are_refused() {
        let locks = |locks: &[(u8, i128)]| {
            judge_list(
                locks
                    .iter()
                    .map(|&(opcode, time)| condition(opcode, [Value::int(time)])),
            )
        };
        // Each kind has its "not before" (80 to 83) and its "before" (84 to 87)
        for from in ASSERT_SECONDS_RELATIVE..=83 {
            let until = from + 4;
            assert!(locks(&[(from, 100), (until, 101)]).is_ok(), "{from}");
            for (first, second) in [
                ((from, 100), (until, 100)),
                ((until, 100), (from, 100)),
                ((from, 100), (until, 50)),
            ] {
                assert_eq!(
                    locks(&[first, second]).unwrap_err(),
                    "two time locks leave no time for the spend",
                    "{from}"
                );
            }
            // The strictest of each counts
            assert_eq!(
                locks(&[(from, 10), (until, 200), (from, 150), (until, 120)]).unwrap_err(),
                "two time locks leave no time for the spend",
                "{from}"
            );
            // Another kind is another clock
            let other = if from < 82 { from + 6 } else { from + 2 };
            assert!(locks(&[(from, 100), (other, 100)]).is_ok(), "{from}");
        }

        // Before the start of the chain is never, and before a coin's own start is left to the
        // chain
        for until in [85, 87] {
            assert_eq!(
                locks(&[(until, 0)]).unwrap_err(),
                "two time locks leave no time for the spend"
            );
        }
        for until in [84, 86] {
            assert!(locks(&[(until, 0)]).is_ok());
        }

        // A lock that always holds isn't one
        assert!(locks(&[(ASSERT_SECONDS_RELATIVE, -1), (84, 0)]).is_ok());
    }

    #[test]
    fn a_coin_of_the_same_block_has_no_age() {
        let with = |other: Value| judge_list([condition(ASSERT_EPHEMERAL, []), other]);
        assert!(with(condition(81, [Value::int(5)])).is_ok());
        assert!(with(condition(87, [Value::int(5)])).is_ok());
        for aged in [
            condition(ASSERT_SECONDS_RELATIVE, [Value::int(5)]),
            condition(82, [Value::int(5)]),
            condition(84, [Value::int(5)]),
            condition(86, [Value::int(5)]),
            // Also one that always holds
            condition(82, [Value::int(-1)]),
            condition(86, [Value::int(0x1_0000_0000)]),
            condition(ASSERT_MY_BIRTH_HEIGHT, [Value::int(5)]),
            condition(ASSERT_MY_BIRTH_SECONDS, [Value::int(5)]),
        ] {
            assert_eq!(
                with(aged.clone()).unwrap_err(),
                "a coin that's created by the same block has no age",
                "{aged:?}"
            );
        }
    }

    #[test]
    fn an_effect_is_what_the_chain_reads_of_a_condition() {
        let effects = |conditions: Vec<Value>| judge_list(conditions).unwrap().effects;
        let hash = || Value::atom([1; 32]);

        // What follows the arguments that a condition takes isn't an effect
        assert_eq!(
            effects(vec![condition(
                ASSERT_MY_AMOUNT,
                [Value::int(1), Value::int(1000)]
            )]),
            effects(vec![condition(ASSERT_MY_AMOUNT, [Value::int(1)])])
        );
        assert_eq!(
            effects(vec![condition(ASSERT_EPHEMERAL, [Value::int(9)])]),
            effects(vec![condition(ASSERT_EPHEMERAL, [])])
        );
        assert_ne!(
            effects(vec![condition(ASSERT_MY_AMOUNT, [Value::int(1)])]),
            effects(vec![condition(ASSERT_MY_AMOUNT, [Value::int(2)])])
        );

        // The memos of a coin are, and what follows them isn't
        let coin = |rest: Vec<Value>| {
            effects(vec![condition(
                CREATE_COIN,
                [hash(), Value::int(1)].into_iter().chain(rest),
            )])
        };
        let memos = |memo: i128| Value::list([Value::int(memo)]);
        assert_ne!(coin(vec![memos(1)]), coin(vec![memos(2)]));
        assert_ne!(coin(vec![memos(1)]), coin(vec![]));
        assert_eq!(coin(vec![Value::nil()]), coin(vec![]));
        assert_eq!(
            coin(vec![memos(1), Value::int(5)]),
            coin(vec![memos(1), Value::int(6)])
        );
        assert_eq!(coin(vec![Value::nil(), Value::int(5)]), coin(vec![]));

        // An absolute lock that always holds says nothing, and a relative one only that the
        // coin has an age
        assert!(effects(vec![condition(81, [Value::int(-1)])]).is_empty());
        assert!(effects(vec![condition(87, [Value::int(0x1_0000_0000)])]).is_empty());
        assert_eq!(
            effects(vec![condition(82, [Value::int(-1)])]),
            effects(vec![condition(82, [Value::int(-2)])])
        );
        assert_eq!(effects(vec![condition(82, [Value::int(-1)])]).len(), 1);
    }

    #[test]
    fn reserved_fees_add_up_to_64_bits() {
        let fee = |fee: i128| condition(RESERVE_FEE, [Value::int(fee)]);
        assert!(judge_list([fee(0x7fff_ffff_ffff_ffff), fee(0x7fff_ffff_ffff_ffff)]).is_ok());
        assert_eq!(
            judge_list([fee(0xffff_ffff_ffff_ffff), fee(1)]).unwrap_err(),
            "the reserved fees are too large"
        );
    }
}
