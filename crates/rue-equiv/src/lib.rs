//! Checks that two builds of a Rue program behave the same on generated solutions.
//!
//! The comparison rule, applied to each solution:
//!
//! 1. If the reference (debug) succeeds, the other side (release) must succeed with the same
//!    output. If the other side runs out of cost or resources, that is a difference.
//! 2. If the reference fails, the other side must fail. Which failure doesn't matter. If the
//!    reference runs out of cost or resources, the run is inconclusive.
//! 3. Exception, for malformed solutions only: either side may fail with a wrong-shape error
//!    (an operator got a pair for an atom) where the other succeeds, because the optimizer
//!    trusts declared types. But a release build that reads a value the debug build doesn't
//!    read (a missing value) is always a difference: a solution can leave out what isn't read.
//! 4. A run whose output looks at a function value is "not comparable", and is counted.
//! 5. A run that hits the cost limit on the reference side is inconclusive. On the other side,
//!    it is a difference when the reference finished, inconclusive when it didn't.
//!
//! The crate reuses [`rue_attack`] for values, shapes, solution generation and running
//! programs with `clvmr`.

mod compare;
mod relation;
mod report;

pub use compare::{CompareConfig, Entrypoint, compare};
pub use relation::Verdict;
pub use report::{ClassCounts, Difference, EntrypointReport, Report, RunOutcome};

/// The kind of a solution that was compared.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SolutionKind {
    /// Matches the declared parameter types.
    Typed,
    /// Doesn't match the declared types.
    Malformed,
    /// A mutation of a solution that was accepted.
    Mutation,
}
