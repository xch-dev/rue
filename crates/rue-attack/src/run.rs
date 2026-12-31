//! Running the compiled program with `clvmr`, the way the chain does.

use std::cell::Cell;

use clvm_utils::{TreeHash, curry_tree_hash, tree_hash, tree_hash_atom, tree_hash_pair};
use clvmr::{
    Allocator, ChiaDialect, ClvmFlags, NodePtr, SExp,
    dialect::{Dialect, OperatorSet},
    error::EvalErr,
    reduction::Response,
    run_program,
    serde::node_from_bytes,
};
use rue_lir::DebugDialect;

use crate::Value;

/// What reading an output costs: for every atom and pair of it, and for every byte of its atoms.
/// A program builds a tree of a hundred thousand nodes for a few thousand cost, by pairing a
/// value with itself again and again, and reading it takes as long as running a program for
/// millions. An output of five conditions costs a few thousand to read.
pub const READ_NODE_COST: u64 = 100;
pub const READ_BYTE_COST: u64 = 1;

/// What an operator that verifies costs at least, which is what a run is charged for one that
/// finds that the signatures or the points don't verify: it fails after it did all of its work,
/// and `clvmr` doesn't say what that would have cost. The costs before and after hard fork 2
/// are both at least these.
const VERIFY_COST: u64 = 1_000_000;
const VERIFY_PAIR_COST: u64 = 1_200_000;
const SECP_VERIFY_COST: u64 = 1_300_000;

/// Why a run gave no output.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RunFailure {
    /// The program raised, or an operator failed.
    Failed,
    /// An operator got a pair for an atom.
    WrongShape,
    /// The program read a value that isn't there: it got an atom for a pair.
    MissingValue,
    /// The allocator or a stack of `clvmr` ran out, which isn't what the program says.
    ResourceLimit,
    /// The run cost more than the limit.
    CostExceeded,
    /// The output is too large to be read: too many nodes, too many bytes, or nested too deep.
    OutputTooLarge,
}

/// The dialect that the programs run with, which also notes how much cost a run has left.
/// `clvmr` doesn't say what a run that fails had cost, but it tells every operator how much
/// there is left to spend.
#[derive(Debug)]
struct Metered {
    dialect: DebugDialect,
    /// What was left of the cost limit when the last operator began.
    left: Cell<u64>,
}

impl Dialect for Metered {
    fn quote_kw(&self) -> u32 {
        self.dialect.quote_kw()
    }

    fn apply_kw(&self) -> u32 {
        self.dialect.apply_kw()
    }

    fn softfork_kw(&self) -> u32 {
        self.dialect.softfork_kw()
    }

    fn softfork_extension(&self, ext: u32) -> OperatorSet {
        self.dialect.softfork_extension(ext)
    }

    fn flags(&self) -> ClvmFlags {
        self.dialect.flags()
    }

    fn gc_candidate(&self, allocator: &Allocator, op: NodePtr) -> bool {
        self.dialect.gc_candidate(allocator, op)
    }

    fn op(
        &self,
        allocator: &mut Allocator,
        op: NodePtr,
        args: NodePtr,
        max_cost: u64,
        extensions: OperatorSet,
    ) -> Response {
        self.left.set(max_cost);
        self.dialect.op(allocator, op, args, max_cost, extensions)
    }

    fn allow_unknown_ops(&self) -> bool {
        self.dialect.allow_unknown_ops()
    }
}

/// The programs of one search and the allocator that they run in. What a run allocates is freed
/// after it, so memory doesn't grow with the number of runs.
#[derive(Debug)]
pub struct Runner {
    allocator: Allocator,
    dialect: Metered,
    max_cost: u64,
    /// The cost of every run so far, and of reading what it output ([`READ_NODE_COST`]). A run
    /// that fails is counted as what it had cost when its last operator began, with what a
    /// verification that failed costs at least, and one that runs out of cost as the limit.
    spent: u64,
}

impl Runner {
    pub fn new(flags: ClvmFlags, max_cost: u64) -> Self {
        Self {
            allocator: Allocator::new(),
            // `debug` statements print nothing here: the replay with `rue debug` shows them
            dialect: Metered {
                dialect: DebugDialect::new(flags, false).with_printer(|_| {}),
                left: Cell::new(max_cost),
            },
            max_cost,
            spent: 0,
        }
    }

    /// The cost of every run so far, and of reading their outputs.
    pub fn spent(&self) -> u64 {
        self.spent
    }

    /// Loads a serialized program, which stays for as long as the runner does.
    pub fn load(&mut self, program: &[u8]) -> Result<NodePtr, EvalErr> {
        node_from_bytes(&mut self.allocator, program)
    }

    pub fn tree_hash(&self, program: NodePtr) -> TreeHash {
        tree_hash(&self.allocator, program)
    }

    /// Runs the program with the arguments.
    pub fn run(&mut self, program: NodePtr, arguments: &Value) -> Result<Value, RunFailure> {
        let checkpoint = self.allocator.checkpoint();
        let result = self.run_inner(program, arguments);
        self.allocator.restore_checkpoint(&checkpoint);
        result
    }

    fn run_inner(&mut self, program: NodePtr, arguments: &Value) -> Result<Value, RunFailure> {
        let arguments = arguments
            .to_node(&mut self.allocator)
            .map_err(|_| RunFailure::Failed)?;
        self.dialect.left.set(self.max_cost);
        match run_program(
            &mut self.allocator,
            &self.dialect,
            program,
            arguments,
            self.max_cost,
        ) {
            Ok(reduction) => {
                // An output that's too large is charged for what was read of it
                let (output, read) = Value::from_node_measured(&self.allocator, reduction.1);
                let reading = (read.nodes as u64)
                    .saturating_mul(READ_NODE_COST)
                    .saturating_add((read.bytes as u64).saturating_mul(READ_BYTE_COST));
                self.spent = self
                    .spent
                    .saturating_add(reduction.0)
                    .saturating_add(reading);
                output.ok_or(RunFailure::OutputTooLarge)
            }
            Err(EvalErr::CostExceeded) => {
                self.spent = self.spent.saturating_add(self.max_cost);
                Err(RunFailure::CostExceeded)
            }
            Err(error) => {
                // Inside of a `softfork` guard, what's left is the guard's own, which is less,
                // so this counts at most the limit and never too little
                let cost = self
                    .max_cost
                    .saturating_sub(self.dialect.left.get())
                    .saturating_add(self.failed_verification(&error))
                    .min(self.max_cost);
                self.spent = self.spent.saturating_add(cost);
                Err(classify(&error))
            }
        }
    }

    /// What the operator that failed costs at least, if it failed after its work was done: a
    /// pairing or a signature that doesn't verify. An operator that fails on an argument has
    /// done less than that, and how much isn't known.
    fn failed_verification(&self, error: &EvalErr) -> u64 {
        match error {
            // The arguments are a point of each group for every pairing, and for
            // `bls_verify` a signature and then a key and a message for each
            EvalErr::BLSPairingIdentityFailed(arguments) | EvalErr::BLSVerifyFailed(arguments) => {
                let mut pairs = 0;
                let mut current = *arguments;
                while let SExp::Pair(_, rest) = self.allocator.sexp(current) {
                    pairs += 1;
                    current = rest;
                }
                VERIFY_COST.saturating_add(VERIFY_PAIR_COST.saturating_mul(pairs / 2))
            }
            EvalErr::Secp256Failed(_) => SECP_VERIFY_COST,
            _ => 0,
        }
    }
}

fn classify(error: &EvalErr) -> RunFailure {
    match error {
        EvalErr::PathIntoAtom => RunFailure::MissingValue,
        EvalErr::InvalidOpArg(_, message) if message.ends_with("of non-cons") => {
            RunFailure::MissingValue
        }
        // Only these: the same error is raised for a bad point or an operand that's too long
        EvalErr::InvalidOpArg(_, message)
            if message.ends_with("on list")
                || message.starts_with("Requires Int Argument")
                || message.ends_with("requires an atom") =>
        {
            RunFailure::WrongShape
        }
        EvalErr::OutOfMemory
        | EvalErr::TooManyPairs
        | EvalErr::TooManyAtoms
        | EvalErr::ValueStackLimitReached(_)
        | EvalErr::EnvironmentStackLimitReached(_) => RunFailure::ResourceLimit,
        _ => RunFailure::Failed,
    }
}

/// The tree hash of a value.
pub fn value_hash(value: &Value) -> TreeHash {
    // Lists are long, so only the first part of a pair recurses
    let mut firsts = Vec::new();
    let mut current = value;
    while let Value::Pair(first, rest) = current {
        firsts.push(value_hash(first));
        current = rest;
    }
    let Value::Atom(bytes) = current else {
        unreachable!()
    };
    let mut hash = tree_hash_atom(bytes);
    for first in firsts.into_iter().rev() {
        hash = tree_hash_pair(first, hash);
    }
    hash
}

/// The puzzle hash of a coin whose puzzle is the program with the values curried in, in the
/// standard way (`(a (q . program) (c (q . value) ... 1))`). With no values, it's the hash of the
/// program itself.
pub fn puzzle_hash(program_hash: TreeHash, curried: &[Value]) -> [u8; 32] {
    if curried.is_empty() {
        return program_hash.to_bytes();
    }
    let hashes: Vec<TreeHash> = curried.iter().map(value_hash).collect();
    curry_tree_hash(program_hash, &hashes).to_bytes()
}

/// Public keys that are valid points, which a made-up atom of 48 bytes isn't: the keys of the
/// secret keys `first..first + count`.
pub fn public_keys(first: u8, count: u8) -> Vec<Vec<u8>> {
    let mut allocator = Allocator::new();
    let dialect = ChiaDialect::new(ClvmFlags::empty());
    (first..first + count)
        .filter_map(|secret| {
            // (pubkey_for_exp (q . secret))
            let program = Value::list([
                Value::int(30),
                Value::pair(Value::int(1), Value::int(i128::from(secret))),
            ])
            .to_node(&mut allocator)
            .ok()?;
            let output = run_program(&mut allocator, &dialect, program, NodePtr::NIL, 10_000_000)
                .ok()?
                .1;
            Some(allocator.atom(output).as_ref().to_vec())
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn made_up_keys_are_distinct_points() {
        let keys = public_keys(1, 4);
        assert_eq!(keys.len(), 4);
        assert!(keys.iter().all(|key| key.len() == 48));
        assert_ne!(keys[0], keys[1]);
        // The key of the secret key 1 is the generator
        assert_eq!(keys[0][..4], [0x97, 0xf1, 0xd3, 0xa7]);
    }

    #[test]
    fn the_puzzle_hash_of_nothing_curried_is_the_programs() {
        let mut runner = Runner::new(ClvmFlags::empty(), 1_000_000);
        // (q . 7)
        let program = runner.load(&[0xff, 0x01, 0x07]).unwrap();
        let hash = runner.tree_hash(program);
        assert_eq!(puzzle_hash(hash, &[]), hash.to_bytes());
        assert_ne!(puzzle_hash(hash, &[Value::int(1)]), hash.to_bytes());
        assert_eq!(runner.run(program, &Value::nil()), Ok(Value::int(7)));
        // Quoting costs 20, and reading the atom of one byte that comes of it costs too
        assert_eq!(runner.spent(), 20 + READ_NODE_COST + READ_BYTE_COST);
    }

    fn load(runner: &mut Runner, program: &Value) -> NodePtr {
        let mut allocator = Allocator::new();
        let node = program.to_node(&mut allocator).unwrap();
        let bytes = clvmr::serde::node_to_bytes(&allocator, node).unwrap();
        runner.load(&bytes).unwrap()
    }

    #[test]
    fn reading_an_output_costs_by_its_size() {
        let quote = |value: Value| Value::pair(Value::int(1), value);
        // (c (q . 1) (q . ())) is cheap to run, and so is a program that pairs a value with
        // itself: (c 1 1), run on what the program before it output, doubles it
        let mut runner = Runner::new(ClvmFlags::empty(), 1_000_000);
        let double = load(
            &mut runner,
            &Value::list([Value::int(4), Value::int(1), Value::int(1)]),
        );
        let mut value = Value::nil();
        let mut ran = 0;
        for _ in 0..10 {
            value = runner.run(double, &value).unwrap();
            ran += 1;
        }
        // 1,023 pairs and 1,024 atoms without a byte, and each run cost the same to run
        assert_eq!(value.size(), 2047);
        let before = runner.spent();
        let larger = runner.run(double, &value).unwrap();
        ran += 1;
        let running = (runner.spent() - before) - 4095 * READ_NODE_COST;
        assert!(running < 200, "{running}");
        // All of them together: what they cost to run, and 3, 7, 15 and so on nodes to read
        let nodes: u64 = (2..=ran + 1).map(|power| (1u64 << power) - 1).sum();
        assert_eq!(runner.spent(), ran * running + nodes * READ_NODE_COST);
        assert_eq!(larger.size(), 4095);

        // The bytes of an atom count as well
        let mut runner = Runner::new(ClvmFlags::empty(), 1_000_000);
        let atom = load(&mut runner, &quote(Value::atom([7; 1000])));
        runner.run(atom, &Value::nil()).unwrap();
        assert_eq!(runner.spent(), 20 + READ_NODE_COST + 1000 * READ_BYTE_COST);
    }

    #[test]
    fn a_verification_that_fails_costs_what_it_costs_at_least() {
        let quote = |value: Value| Value::pair(Value::int(1), value);
        let key = public_keys(1, 1).remove(0);
        // (bls_pairing_identity (q . key) (g2_map (q . "m")) ..), which is the identity for
        // no number of the same pairing
        let pairing = |pairs: usize| {
            Value::list(
                std::iter::once(Value::int(58)).chain((0..pairs).flat_map(|_| {
                    [
                        quote(Value::atom(key.clone())),
                        Value::list([Value::int(57), quote(Value::atom(*b"m"))]),
                    ]
                })),
            )
        };
        let failed = |pairs: usize| {
            let mut runner = Runner::new(ClvmFlags::empty(), 100_000_000);
            let program = load(&mut runner, &pairing(pairs));
            assert_eq!(runner.run(program, &Value::nil()), Err(RunFailure::Failed));
            runner.spent()
        };
        // What came before the pairing costs more with every argument, and the pairing itself
        // is charged at least its base and what a pair of points costs
        let (one, two) = (failed(1), failed(2));
        assert!(one >= VERIFY_COST + VERIFY_PAIR_COST, "{one}");
        assert!(two >= one + VERIFY_PAIR_COST, "{two}");
        // And never more than it costs where it holds, which is 3,000,000 and 1,200,000 for
        // each pair of points, after a `g2_map` for each
        assert!(two < 2 * one, "{two}");
    }

    #[test]
    fn a_run_that_fails_costs_what_it_had_cost_by_then() {
        let mut runner = Runner::new(ClvmFlags::empty(), 1_000_000);
        // (x (sha256 (q . 1) (q . 2))): hashes, which costs, and then raises
        let program = Value::list([
            Value::int(8),
            Value::list([
                Value::int(11),
                Value::pair(Value::int(1), Value::int(1)),
                Value::pair(Value::int(1), Value::int(2)),
            ]),
        ]);
        let mut allocator = Allocator::new();
        let node = program.to_node(&mut allocator).unwrap();
        let bytes = clvmr::serde::node_to_bytes(&allocator, node).unwrap();
        let program = runner.load(&bytes).unwrap();

        assert_eq!(runner.run(program, &Value::nil()), Err(RunFailure::Failed));
        let failed = runner.spent();
        // The hash alone costs more than 500, and the whole run far less than the limit
        assert!((500..10_000).contains(&failed), "{failed}");

        // Each failure counts again, and one that runs out of cost counts as the limit
        assert_eq!(runner.run(program, &Value::nil()), Err(RunFailure::Failed));
        assert_eq!(runner.spent(), 2 * failed);

        let mut runner = Runner::new(ClvmFlags::empty(), 100);
        let program = runner.load(&bytes).unwrap();
        assert_eq!(
            runner.run(program, &Value::nil()),
            Err(RunFailure::CostExceeded)
        );
        assert_eq!(runner.spent(), 100);
    }
}
