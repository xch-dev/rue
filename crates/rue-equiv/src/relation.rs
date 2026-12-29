//! The rule for whether two runs of the same entrypoint agree.

use crate::RunOutcome;

/// What comparing two runs of the same solution gave.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Verdict {
    /// Both sides agree: same output, or both fail.
    Same,
    /// The sides disagree: one succeeds and the other fails, or they output different values.
    Different,
    /// On a malformed solution, the reference failed and the other side succeeded. The docs
    /// allow the two builds to differ on malformed solutions where an operator gets the wrong
    /// kind of value (atom for a pair or the reverse).
    AllowedDifference,
    /// One side's output looks at a function value, which the two builds may represent
    /// differently. Not comparable.
    NotComparable,
    /// One side hit the cost limit. Inconclusive.
    Inconclusive,
}

/// Compares two run outcomes by the rule in the crate docs.
///
/// `malformed` is whether the solution was malformed (not matching the declared types). The
/// allowed-difference exception applies only to malformed solutions.
///
/// The reference is the debug build; the other is the release build. On a malformed solution,
/// the debug build may fail where the release build succeeds (an operator got an atom for a
/// pair or the reverse); this is a documented difference. The reverse (debug succeeds, release
/// fails) is always a difference.
///
/// `OutputTooLarge` means the program succeeded but the output exceeded the reading limits.
/// Two large outputs are Same (both hit the same limit). A large output against a failure is
/// Different (one succeeded, one failed). A large output against a normal output is Different
/// (the outputs can't be compared, but one was too large and the other wasn't).
pub fn compare_outcomes(reference: &RunOutcome, other: &RunOutcome, malformed: bool) -> Verdict {
    // Cost limit on either side: inconclusive
    if matches!(reference, RunOutcome::CostExceeded) || matches!(other, RunOutcome::CostExceeded) {
        return Verdict::Inconclusive;
    }

    // Function value on either side: not comparable
    if matches!(reference, RunOutcome::FunctionValue) || matches!(other, RunOutcome::FunctionValue)
    {
        return Verdict::NotComparable;
    }

    match (reference, other) {
        // Both succeed: outputs must be equal
        (RunOutcome::Output(a), RunOutcome::Output(b)) => {
            if a == b {
                Verdict::Same
            } else {
                Verdict::Different
            }
        }
        // Both hit the output size limit: both succeeded, treat as Same
        (RunOutcome::OutputTooLarge, RunOutcome::OutputTooLarge) => Verdict::Same,
        // One succeeded with a large output, the other failed: Different
        (RunOutcome::OutputTooLarge, RunOutcome::Failed) => Verdict::Different,
        (RunOutcome::Failed, RunOutcome::OutputTooLarge) => Verdict::Different,
        // One succeeded with a large output, the other succeeded normally: Different
        (RunOutcome::OutputTooLarge, RunOutcome::Output(_)) => Verdict::Different,
        (RunOutcome::Output(_), RunOutcome::OutputTooLarge) => Verdict::Different,
        // Reference succeeds, other fails: always different
        (RunOutcome::Output(_), RunOutcome::Failed) => Verdict::Different,
        // Reference fails, other succeeds: allowed on malformed solutions (type error),
        // different on typed ones
        (RunOutcome::Failed, RunOutcome::Output(_)) => {
            if malformed {
                Verdict::AllowedDifference
            } else {
                Verdict::Different
            }
        }
        // Both fail: same (which failure doesn't matter)
        (RunOutcome::Failed, RunOutcome::Failed) => Verdict::Same,
        // CostExceeded and FunctionValue already handled above
        (RunOutcome::CostExceeded, _) | (_, RunOutcome::CostExceeded) => Verdict::Inconclusive,
        (RunOutcome::FunctionValue, _) | (_, RunOutcome::FunctionValue) => Verdict::NotComparable,
    }
}
