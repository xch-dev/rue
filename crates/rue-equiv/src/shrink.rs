//! Shrinking a difference: replace parts of the solution with simpler values while the verdict
//! stays `Different`.

use clvmr::error::EvalErr;
use rue_attack::{Runner, Target, Value};

use crate::{
    CompareConfig, Difference, Entrypoint, SolutionKind, Verdict, compare::run_outcome,
    relation::compare_outcomes,
};

/// Tries to make a difference smaller: replaces parts of the solution with nil or one, while
/// the verdict is still `Different`. The kind is recomputed for each candidate, since a shrunk
/// solution may no longer match the declared types.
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

    let solution_size = best.solution.size();
    for index in 0..solution_size {
        for replacement in [Value::nil(), Value::int(1)] {
            let candidate = best.solution.with_part(index, replacement);
            if candidate == best.solution {
                continue;
            }

            let arguments = Target::arguments(&best.curried, &candidate);
            let ref_outcome = run_outcome(&mut reference_runner, reference_program, &arguments);
            let other_outcome = run_outcome(&mut other_runner, other_program, &arguments);

            // Recompute the kind: a shrunk solution may no longer match the types
            let kind = if target.is_typed(&candidate) {
                SolutionKind::Typed
            } else {
                SolutionKind::Malformed
            };
            let malformed = kind != SolutionKind::Typed;

            // Keep the candidate only if the verdict is still Different and it's smaller
            let verdict = compare_outcomes(&ref_outcome, &other_outcome, malformed);
            if verdict == Verdict::Different && candidate.weight() < best.solution.weight() {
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
