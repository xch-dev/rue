//! Shrinking a difference: replace parts of the solution with simpler values while the verdict
//! stays `Different`.

use clvmr::error::EvalErr;
use rue_attack::{Runner, Target, Value};

use crate::{
    CompareConfig, Difference, Entrypoint, RunOutcome, SolutionKind, Verdict, compare::run_outcome,
    relation::compare_outcomes,
};

/// How many runs shrinking may spend before it stops, as a fraction of the total cost budget.
const SHRINK_BUDGET_FRACTION: u64 = 4;

/// The broad class of a run outcome, for keeping the same pair of classes while shrinking.
/// A difference that was `Output` against `Failed` must stay `Output` against `Failed`: going
/// from typed to malformed, or from one failure kind to another, swaps the difference for a
/// different one the user didn't ask about.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum OutcomeClass {
    Output,
    Failed,
    RanOut,
    TooLarge,
    FunctionValue,
}

fn outcome_class(outcome: &RunOutcome) -> OutcomeClass {
    match outcome {
        RunOutcome::Output(_) => OutcomeClass::Output,
        RunOutcome::Failed | RunOutcome::WrongShape | RunOutcome::MissingValue => {
            OutcomeClass::Failed
        }
        RunOutcome::CostExceeded | RunOutcome::ResourceLimit => OutcomeClass::RanOut,
        RunOutcome::OutputTooLarge => OutcomeClass::TooLarge,
        RunOutcome::FunctionValue => OutcomeClass::FunctionValue,
    }
}

/// Tries to make a difference smaller: replaces parts of the solution with nil or one, while
/// the verdict is still `Different`, the solution kind is unchanged, and the pair of outcome
/// classes is unchanged. A shrunk solution that would change any of these is rejected, so the
/// difference the user sees is the one that was found, only smaller.
///
/// Shrinking stops when the cost budget runs out. The budget is a fraction of the total cost
/// budget, so that shrinking one difference doesn't starve the comparison.
///
/// Returns the smallest difference found, which may be the original.
pub fn shrink(
    config: &CompareConfig,
    entrypoint: &Entrypoint,
    difference: &Difference,
) -> Result<Difference, EvalErr> {
    let target = &entrypoint.target;
    let mut reference_runner = Runner::new(target.flags, config.max_cost);
    let mut other_runner = Runner::new(target.flags, config.max_cost);

    let reference_program = reference_runner.load(&entrypoint.reference_program)?;
    let other_program = other_runner.load(&entrypoint.other_program)?;

    let mut best = difference.clone();
    let original_kind = difference.kind;
    let original_ref_class = outcome_class(&difference.reference);
    let original_other_class = outcome_class(&difference.other);
    let shrink_budget = config.max_total_cost / SHRINK_BUDGET_FRACTION;
    let mut spent: u64 = 0;

    let solution_size = best.solution.size();
    'outer: for index in 0..solution_size {
        for replacement in [Value::nil(), Value::int(1)] {
            if spent >= shrink_budget {
                break 'outer;
            }

            let candidate = best.solution.with_part(index, replacement);
            if candidate == best.solution {
                continue;
            }

            // Check the weight before running: a candidate that isn't smaller isn't worth
            // the cost of running it.
            if candidate.weight() >= best.solution.weight() {
                continue;
            }

            let arguments = Target::arguments(&best.curried, &candidate);
            let spent_before = reference_runner.spent() + other_runner.spent();
            let ref_outcome = run_outcome(&mut reference_runner, reference_program, &arguments);
            let other_outcome = run_outcome(&mut other_runner, other_program, &arguments);
            let spent_after = reference_runner.spent() + other_runner.spent();
            spent = spent.saturating_add(spent_after.saturating_sub(spent_before));

            // The kind must not change: a typed difference must stay typed, and a malformed
            // one must stay malformed. Going from typed to malformed swaps the difference for
            // a missing-argument witness the user never asked for.
            let kind = if target.is_typed(&candidate) {
                SolutionKind::Typed
            } else {
                SolutionKind::Malformed
            };
            if kind != original_kind {
                continue;
            }

            // The pair of outcome classes must not change either.
            if outcome_class(&ref_outcome) != original_ref_class
                || outcome_class(&other_outcome) != original_other_class
            {
                continue;
            }

            // Keep the candidate only if the verdict is still Different
            let malformed = kind != SolutionKind::Typed;
            let verdict = compare_outcomes(&ref_outcome, &other_outcome, malformed);
            if verdict == Verdict::Different {
                best = Difference {
                    curried: best.curried.clone(),
                    solution: candidate,
                    reference: ref_outcome,
                    other: other_outcome,
                    kind,
                };
            }
        }
    }

    Ok(best)
}

#[cfg(test)]
mod tests {
    use rue_attack::AtomShape;

    use super::*;
    use crate::testing::{built, op, quote};

    const INT: (AtomShape, bool) = (AtomShape::Int, false);

    fn difference(entrypoint: &Entrypoint, solution: Value) -> Difference {
        let config = CompareConfig::default();
        let mut runner = Runner::new(entrypoint.target.flags, config.max_cost);
        let reference = runner.load(&entrypoint.reference_program).unwrap();
        let other = runner.load(&entrypoint.other_program).unwrap();
        Difference {
            curried: Vec::new(),
            reference: run_outcome(&mut runner, reference, &solution),
            other: run_outcome(&mut runner, other, &solution),
            solution,
            kind: SolutionKind::Typed,
        }
    }

    #[test]
    fn a_typed_difference_stays_typed() {
        // Only the first integer is read, so a solution without the second still differs
        let entrypoint = built(&Value::int(2), &quote(Value::int(5)), &[INT, INT]);
        let found = difference(
            &entrypoint,
            Value::list([Value::int(1000), Value::int(3000)]),
        );
        let shrunk = shrink(&CompareConfig::default(), &entrypoint, &found).unwrap();

        assert!(shrunk.solution.weight() < found.solution.weight());
        assert_eq!(shrunk.kind, SolutionKind::Typed);
        assert!(entrypoint.target.is_typed(&shrunk.solution));
    }

    #[test]
    fn a_failure_stays_a_failure() {
        // One side fails above 5, and returns something else below that
        let failing = op(
            2,
            [
                op(
                    3,
                    [
                        op(21, [Value::int(2), quote(Value::int(5))]),
                        quote(op(8, [])),
                        quote(quote(Value::int(7))),
                    ],
                ),
                Value::int(1),
            ],
        );
        let returned = Value::int(2);

        for (reference, other) in [(&returned, &failing), (&failing, &returned)] {
            let entrypoint = built(reference, other, &[INT]);
            let found = difference(&entrypoint, Value::list([Value::int(1000)]));
            let shrunk = shrink(&CompareConfig::default(), &entrypoint, &found).unwrap();
            assert_eq!(
                shrunk.reference == RunOutcome::Failed,
                reference == &failing
            );
            assert_eq!(shrunk.other == RunOutcome::Failed, other == &failing);
        }
    }

    #[test]
    fn shrinking_stops_when_its_budget_runs_out() {
        let entrypoint = built(&Value::int(2), &quote(Value::int(5)), &[INT]);
        let found = difference(&entrypoint, Value::list([Value::int(1000)]));
        let solution = |max_total_cost| {
            let config = CompareConfig {
                max_total_cost,
                ..CompareConfig::default()
            };
            shrink(&config, &entrypoint, &found).unwrap().solution
        };

        assert_ne!(solution(10_000), found.solution);
        // Enough for the first run, which leaves out the whole solution and isn't kept
        assert_eq!(solution(SHRINK_BUDGET_FRACTION), found.solution);
    }
}
