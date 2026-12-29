//! Checks that two builds of a Rue program behave the same on generated solutions.
//!
//! The comparison rule, applied to each solution:
//!
//! 1. If the reference succeeds, the other side must succeed with the same output.
//! 2. If the reference fails, the other side must fail. Which failure doesn't matter.
//! 3. Exception, for malformed solutions only: the reference (debug) may fail where the other
//!    (release) succeeds, when an operator got an atom for a pair or the reverse. This is what
//!    the option docs and the ports' README already describe. The reverse (reference succeeds,
//!    other fails) is always a difference.
//! 4. A run whose output looks at a function value is "not comparable", and is counted.
//! 5. A run that hits the cost limit on either side is inconclusive.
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
