//! Checks that two builds of a Rue program behave the same on generated solutions.
//!
//! The comparison rule, applied to each solution, with the debug build as the reference and the
//! release build as the other side:
//!
//! 1. If the reference succeeds, the other side must succeed with the same output. If the other
//!    side runs out of cost or resources instead, that is a difference.
//! 2. If the reference fails, the other side must fail. Which failure doesn't matter.
//! 3. Exception, for malformed solutions only, because the optimizer trusts declared types:
//!    either side may fail with a wrong-shape error (an operator got a pair for an atom) where
//!    the other succeeds, and the reference may fail on a missing value (it read a pair where
//!    there is an atom) where the other side succeeds. The reverse of the second is always a
//!    difference: a release build that reads a value the debug build doesn't read breaks the
//!    solutions that leave out what isn't read. What only the other side accepts is counted
//!    separately, since `rue equiv`, which compares any two programs, reports it as a difference.
//! 4. A run whose output looks at a function value is "not comparable", and is counted.
//! 5. A run is inconclusive, and is counted, if the reference runs out of cost or resources, if
//!    the reference fails and the other side runs out (it may or may not have failed as well),
//!    or if both outputs are too large to read. An output that is too large on one side only is
//!    a difference.
//!
//! A malformed solution is a typed one with one part replaced. A replacement can leave it
//! within the declared types (another integer, or anything where the type is `Any`), and such a
//! solution is held to the rule for typed solutions and counted with them.
//!
//! # Known limits
//!
//! - Nothing detects a function value yet, so rule 4 never applies. An entrypoint whose output
//!   depends on the code of a function value (its tree hash, say) shows as a difference, and
//!   the caller has to know about it (the snapshot tests list it in `tests/equiv/allow.yaml`).
//! - A generated function value returns a value of its result type and ignores its arguments,
//!   so a difference that only shows when a function argument is called with particular
//!   arguments isn't found.
//! - A typed solution matches the declared types and nothing more. Where a program narrows a
//!   value with `unchecked_cast`, one build may fail with a wrong-shape error on a typed
//!   solution where the other succeeds, and that is reported as a difference.
//! - Failures are told apart by the error text of `clvmr`. A pair where a `substr` index, a
//!   shift amount or a point is expected counts as an ordinary failure, not as a wrong shape,
//!   which errs on the side of reporting a difference.
//! - A run that is inconclusive or not comparable compared nothing. The report counts them, and
//!   it's up to the caller to show the counts.
//!
//! The crate reuses [`rue_attack`] for values, shapes, solution generation and running
//! programs with `clvmr`.

mod compare;
mod relation;
mod report;
mod shrink;
#[cfg(test)]
mod testing;

pub use compare::{CompareConfig, Entrypoint, compare};
pub use relation::Verdict;
pub use report::{ClassCounts, Difference, EntrypointReport, Report, RunOutcome};
pub use shrink::shrink;

/// The kind of a solution that was compared.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SolutionKind {
    /// Matches the declared parameter types: generated to, or malformed in a way that still
    /// does.
    Typed,
    /// Doesn't match the declared types.
    Malformed,
    /// A mutation of a solution that was accepted. Parameters unchanged from the accepted
    /// solution count as typed; only changed ones are checked against their shapes.
    Mutation,
}
