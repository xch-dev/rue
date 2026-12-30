//! Shrinking a difference: replace parts of the solution with simpler values while both sides
//! keep the same pair of outcome classes.

use clvmr::error::EvalErr;
use rue_attack::{Runner, Target, Value};

use crate::{CompareConfig, Difference, Entrypoint, RunOutcome, compare::run_outcome};

/// Values that a part of a solution is replaced with, simplest first.
fn replacements() -> [Value; 2] {
    [Value::nil(), Value::int(0)]
}

/// Tries to make a difference smaller: replaces parts of the solution with nil, zero, or
/// shorter lists, while both sides keep the same pair of outcome classes (both succeed, both
/// fail, or the same success/failure split).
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

    // Try replacing each part of the solution with each replacement value
    let solution_size = best.solution.size();
    for index in 0..solution_size {
        for replacement in replacements() {
            let candidate = best.solution.with_part(index, replacement.clone());
            if candidate == best.solution {
                continue;
            }

            let arguments = Target::arguments(&best.curried, &candidate);
            let ref_outcome = run_outcome(&mut reference_runner, reference_program, &arguments);
            let other_outcome = run_outcome(&mut other_runner, other_program, &arguments);

            // Keep the candidate only if both sides have the same outcome classes as before
            if same_classes(&ref_outcome, &best.reference)
                && same_classes(&other_outcome, &best.other)
                && candidate.weight() < best.solution.weight()
            {
                best = Difference {
                    curried: best.curried.clone(),
                    solution: candidate,
                    reference: ref_outcome,
                    other: other_outcome,
                    kind: best.kind,
                };
            }
        }
    }

    Ok(best)
}

/// Whether two outcomes are of the same class: both succeed, both fail, or both are
/// inconclusive. The specific output or error doesn't matter.
fn same_classes(a: &RunOutcome, b: &RunOutcome) -> bool {
    use RunOutcome::{
        CostExceeded, Failed, FunctionValue, MissingValue, Output, OutputTooLarge, ResourceLimit,
        WrongShape,
    };
    match (a, b) {
        (Output(_), Output(_)) => true,
        (OutputTooLarge, OutputTooLarge) => true,
        (Failed, Failed) => true,
        (WrongShape, WrongShape) => true,
        (MissingValue, MissingValue) => true,
        (ResourceLimit, ResourceLimit) => true,
        (CostExceeded, CostExceeded) => true,
        (FunctionValue, FunctionValue) => true,
        // A failure of any kind is the same class as another failure
        (Failed | WrongShape | MissingValue, Failed | WrongShape | MissingValue) => true,
        _ => false,
    }
}
