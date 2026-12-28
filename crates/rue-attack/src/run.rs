//! Running the compiled program with `clvmr`, the way the chain does.

use clvm_utils::{TreeHash, curry_tree_hash, tree_hash, tree_hash_atom, tree_hash_pair};
use clvmr::{
    Allocator, ChiaDialect, ClvmFlags, NodePtr, error::EvalErr, run_program, serde::node_from_bytes,
};
use rue_lir::DebugDialect;

use crate::Value;

/// Why a run gave no output.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RunFailure {
    /// The program raised, or an operator failed.
    Failed,
    /// The run cost more than the limit.
    CostExceeded,
    /// The output is too large to be a spend's conditions.
    OutputTooLarge,
}

/// The programs of one search and the allocator that they run in. What a run allocates is freed
/// after it, so memory doesn't grow with the number of runs.
#[derive(Debug)]
pub struct Runner {
    allocator: Allocator,
    dialect: DebugDialect,
    max_cost: u64,
    /// The cost of every run so far. A run that fails is counted as nothing, since `clvmr`
    /// doesn't say what it cost, except one that runs out of cost, which cost the limit.
    spent: u64,
}

impl Runner {
    pub fn new(flags: ClvmFlags, max_cost: u64) -> Self {
        Self {
            allocator: Allocator::new(),
            // `debug` statements print nothing here: the replay with `rue debug` shows them
            dialect: DebugDialect::new(flags, false).with_printer(|_| {}),
            max_cost,
            spent: 0,
        }
    }

    /// The cost of every run so far.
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
        match run_program(
            &mut self.allocator,
            &self.dialect,
            program,
            arguments,
            self.max_cost,
        ) {
            Ok(reduction) => {
                self.spent = self.spent.saturating_add(reduction.0);
                Value::from_node(&self.allocator, reduction.1).ok_or(RunFailure::OutputTooLarge)
            }
            Err(EvalErr::CostExceeded) => {
                self.spent = self.spent.saturating_add(self.max_cost);
                Err(RunFailure::CostExceeded)
            }
            Err(_) => Err(RunFailure::Failed),
        }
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
        // Quoting costs 20
        assert_eq!(runner.spent(), 20);
    }
}
