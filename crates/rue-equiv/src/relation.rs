//! The rule for whether two runs of the same entrypoint agree.

use crate::RunOutcome;

/// What comparing two runs of the same solution gave.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Verdict {
    /// Both sides agree: same output, or both fail.
    Same,
    /// The sides disagree: one succeeds and the other fails, they output different values, or
    /// the reference succeeds and the other runs out of cost or resources.
    Different,
    /// On a malformed solution, one side failed with a wrong-shape error (an operator got a
    /// pair for an atom) where the other succeeded, or the reference failed on a missing value
    /// (it read what isn't there) where the other succeeded. The optimizer trusts declared
    /// types, so this is a documented difference for malformed inputs only. A missing value on
    /// the other side is never allowed when the reference succeeded.
    AllowedDifference,
    /// One side's output looks at a function value, which the two builds may represent
    /// differently. Not comparable. Nothing detects a function value yet (see the crate docs).
    NotComparable,
    /// Nothing was compared: the reference ran out of cost or resources, the reference failed
    /// and the other side ran out, or both sides produced outputs too large to compare.
    Inconclusive,
}

/// Compares two run outcomes by the rule in the crate docs.
///
/// `malformed` is whether the solution was malformed (not matching the declared types). The
/// allowed-difference exception applies only to malformed solutions.
///
/// The reference is the debug build; the other is the release build. On a malformed solution,
/// either build may fail with a wrong-shape error where the other succeeds: the optimizer
/// trusts declared types and may evaluate an operation the debug build skips (or vice versa).
/// The debug build may also fail on a missing value where the release build succeeds, but not
/// the reverse. This is a documented difference for malformed inputs only; on typed solutions
/// any success/failure mismatch is a difference.
///
/// `OutputTooLarge` means the program succeeded but the output exceeded the reading limits.
/// Two large outputs are Inconclusive (they can't be compared). A large output against a
/// failure is Different (one succeeded, one failed).
pub fn compare_outcomes(reference: &RunOutcome, other: &RunOutcome, malformed: bool) -> Verdict {
    use RunOutcome::{
        CostExceeded, Failed, FunctionValue, MissingValue, Output, OutputTooLarge, ResourceLimit,
        WrongShape,
    };
    match (reference, other) {
        (FunctionValue, _) | (_, FunctionValue) => Verdict::NotComparable,
        // The reference ran out, so nothing is known about it
        (CostExceeded | ResourceLimit, _) => Verdict::Inconclusive,
        // The reference succeeded within the limits and the other didn't finish
        (Output(_) | OutputTooLarge, CostExceeded | ResourceLimit) => Verdict::Different,
        // The reference failed, and the other may or may not have with more to spend
        (_, CostExceeded | ResourceLimit) => Verdict::Inconclusive,
        (Output(a), Output(b)) if a == b => Verdict::Same,
        // Both succeeded, and neither output was compared
        (OutputTooLarge, OutputTooLarge) => Verdict::Inconclusive,
        (Failed | WrongShape | MissingValue, Failed | WrongShape | MissingValue) => Verdict::Same,
        // On a malformed solution, either side may fail with a wrong-shape error where the
        // other succeeds: the optimizer trusts declared types. But a release build that reads a
        // value the debug build doesn't read is a bug: a solution can leave out what isn't read
        // (see `rue_hir::lower::eager`).
        (WrongShape | MissingValue, Output(_) | OutputTooLarge) if malformed => {
            Verdict::AllowedDifference
        }
        (Output(_) | OutputTooLarge, WrongShape) if malformed => Verdict::AllowedDifference,
        _ => Verdict::Different,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use rue_attack::Value;

    fn output() -> RunOutcome {
        RunOutcome::Output(Value::nil())
    }

    fn other_output() -> RunOutcome {
        RunOutcome::Output(Value::int(1))
    }

    #[test]
    fn same_output_is_same() {
        assert_eq!(compare_outcomes(&output(), &output(), false), Verdict::Same);
    }

    #[test]
    fn different_outputs_are_different() {
        assert_eq!(
            compare_outcomes(&output(), &other_output(), false),
            Verdict::Different
        );
    }

    #[test]
    fn both_failed_is_same() {
        assert_eq!(
            compare_outcomes(&RunOutcome::Failed, &RunOutcome::Failed, false),
            Verdict::Same
        );
        assert_eq!(
            compare_outcomes(&RunOutcome::WrongShape, &RunOutcome::Failed, false),
            Verdict::Same
        );
    }

    #[test]
    fn reference_succeeds_other_fails_is_different() {
        // N1: a release build that never finishes must be caught
        assert_eq!(
            compare_outcomes(&output(), &RunOutcome::Failed, false),
            Verdict::Different
        );
        assert_eq!(
            compare_outcomes(&output(), &RunOutcome::CostExceeded, false),
            Verdict::Different
        );
        assert_eq!(
            compare_outcomes(&output(), &RunOutcome::ResourceLimit, false),
            Verdict::Different
        );
    }

    #[test]
    fn reference_fails_other_succeeds_typed_is_different() {
        assert_eq!(
            compare_outcomes(&RunOutcome::Failed, &output(), false),
            Verdict::Different
        );
        assert_eq!(
            compare_outcomes(&RunOutcome::WrongShape, &output(), false),
            Verdict::Different
        );
    }

    #[test]
    fn wrong_shape_on_malformed_is_allowed() {
        // C2: only WrongShape is allowed, not a dropped guard (Failed)
        assert_eq!(
            compare_outcomes(&RunOutcome::WrongShape, &output(), true),
            Verdict::AllowedDifference
        );
        // N5: the reverse is also allowed (eager optimizer trusts declared types)
        assert_eq!(
            compare_outcomes(&output(), &RunOutcome::WrongShape, true),
            Verdict::AllowedDifference
        );
        // But a regular failure is not allowed, even on malformed
        assert_eq!(
            compare_outcomes(&RunOutcome::Failed, &output(), true),
            Verdict::Different
        );
        assert_eq!(
            compare_outcomes(&output(), &RunOutcome::Failed, true),
            Verdict::Different
        );
    }

    #[test]
    fn a_value_that_only_the_release_build_reads_is_different() {
        for malformed in [false, true] {
            for reference in [output(), RunOutcome::OutputTooLarge] {
                assert_eq!(
                    compare_outcomes(&reference, &RunOutcome::MissingValue, malformed),
                    Verdict::Different
                );
            }
        }
        // The release build may leave out a read that the debug build fails on
        assert_eq!(
            compare_outcomes(&RunOutcome::MissingValue, &output(), true),
            Verdict::AllowedDifference
        );
        assert_eq!(
            compare_outcomes(&RunOutcome::MissingValue, &output(), false),
            Verdict::Different
        );
    }

    #[test]
    fn cost_exceeded_on_reference_is_inconclusive() {
        assert_eq!(
            compare_outcomes(&RunOutcome::CostExceeded, &output(), false),
            Verdict::Inconclusive
        );
        assert_eq!(
            compare_outcomes(&RunOutcome::CostExceeded, &RunOutcome::Failed, false),
            Verdict::Inconclusive
        );
    }

    #[test]
    fn cost_exceeded_on_other_when_reference_finished_is_different() {
        // N1: debug succeeded, release ran out of cost — this is a real difference
        assert_eq!(
            compare_outcomes(&output(), &RunOutcome::CostExceeded, false),
            Verdict::Different
        );
    }

    #[test]
    fn cost_exceeded_on_other_when_reference_failed_is_inconclusive() {
        for malformed in [false, true] {
            for reference in [
                RunOutcome::Failed,
                RunOutcome::WrongShape,
                RunOutcome::MissingValue,
            ] {
                for other in [RunOutcome::CostExceeded, RunOutcome::ResourceLimit] {
                    assert_eq!(
                        compare_outcomes(&reference, &other, malformed),
                        Verdict::Inconclusive
                    );
                }
            }
        }
    }

    #[test]
    fn both_running_out_is_inconclusive() {
        for reference in [RunOutcome::CostExceeded, RunOutcome::ResourceLimit] {
            for other in [RunOutcome::CostExceeded, RunOutcome::ResourceLimit] {
                assert_eq!(
                    compare_outcomes(&reference, &other, false),
                    Verdict::Inconclusive
                );
            }
        }
    }

    #[test]
    fn a_malformed_solution_does_not_excuse_running_out_or_another_output() {
        for other in [
            RunOutcome::CostExceeded,
            RunOutcome::ResourceLimit,
            other_output(),
            RunOutcome::OutputTooLarge,
        ] {
            assert_eq!(
                compare_outcomes(&output(), &other, true),
                Verdict::Different
            );
        }
    }

    #[test]
    fn any_two_failures_are_the_same() {
        let failures = [
            RunOutcome::Failed,
            RunOutcome::WrongShape,
            RunOutcome::MissingValue,
        ];
        for malformed in [false, true] {
            for reference in &failures {
                for other in &failures {
                    assert_eq!(compare_outcomes(reference, other, malformed), Verdict::Same);
                }
            }
        }
    }

    #[test]
    fn resource_limit_behaves_like_cost_exceeded() {
        assert_eq!(
            compare_outcomes(&RunOutcome::ResourceLimit, &output(), false),
            Verdict::Inconclusive
        );
        assert_eq!(
            compare_outcomes(&output(), &RunOutcome::ResourceLimit, false),
            Verdict::Different
        );
    }

    #[test]
    fn two_large_outputs_are_inconclusive() {
        // N3: two different large outputs can't be compared
        assert_eq!(
            compare_outcomes(
                &RunOutcome::OutputTooLarge,
                &RunOutcome::OutputTooLarge,
                false
            ),
            Verdict::Inconclusive
        );
    }

    #[test]
    fn large_output_vs_failure_is_different() {
        assert_eq!(
            compare_outcomes(&RunOutcome::OutputTooLarge, &RunOutcome::Failed, false),
            Verdict::Different
        );
        assert_eq!(
            compare_outcomes(&RunOutcome::Failed, &RunOutcome::OutputTooLarge, false),
            Verdict::Different
        );
    }

    #[test]
    fn large_output_vs_normal_output_is_different() {
        assert_eq!(
            compare_outcomes(&RunOutcome::OutputTooLarge, &output(), false),
            Verdict::Different
        );
        assert_eq!(
            compare_outcomes(&output(), &RunOutcome::OutputTooLarge, false),
            Verdict::Different
        );
    }

    #[test]
    fn large_output_vs_wrong_shape_on_malformed_is_allowed() {
        // N4: on malformed, wrong shape is allowed regardless of output size
        assert_eq!(
            compare_outcomes(&RunOutcome::WrongShape, &RunOutcome::OutputTooLarge, true),
            Verdict::AllowedDifference
        );
        assert_eq!(
            compare_outcomes(&RunOutcome::OutputTooLarge, &RunOutcome::WrongShape, true),
            Verdict::AllowedDifference
        );
    }

    #[test]
    fn function_value_is_not_comparable() {
        assert_eq!(
            compare_outcomes(&RunOutcome::FunctionValue, &output(), false),
            Verdict::NotComparable
        );
        assert_eq!(
            compare_outcomes(&output(), &RunOutcome::FunctionValue, false),
            Verdict::NotComparable
        );
    }
}
