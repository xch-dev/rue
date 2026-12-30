//! The comparison engine: run both builds on generated solutions and compare.

use clvmr::error::EvalErr;
use rue_attack::{
    AtomShape, Generator, Parameter, Pool, Rng, Runner, Shape, ShapeId, Shapes, Side, Target,
    Value, public_keys,
};

use crate::{
    ClassCounts, Difference, EntrypointReport, Report, RunOutcome, SolutionKind, Verdict,
    relation::compare_outcomes,
};

/// Configuration for a comparison run.
#[derive(Debug, Clone, Copy)]
pub struct CompareConfig {
    /// What the random choices are made from, so that the same seed finds the same solutions.
    pub seed: u64,
    /// How many typed solutions to run per entrypoint.
    pub typed_runs: u64,
    /// How many typed solutions to malform and run per entrypoint. One that still matches the
    /// declared types afterwards is compared, and counted, as a typed solution.
    pub malformed_runs: u64,
    /// The most that one run may cost.
    pub max_cost: u64,
    /// The most that all runs together may cost, after which the comparison stops. Typed and
    /// malformed runs each get half of this budget.
    pub max_total_cost: u64,
    /// The most differences kept per entrypoint. Later ones are counted, not kept.
    pub max_differences: usize,
}

impl Default for CompareConfig {
    fn default() -> Self {
        Self {
            seed: 0,
            typed_runs: 64,
            malformed_runs: 64,
            max_cost: 50_000_000,
            max_total_cost: 10_000_000_000,
            max_differences: 16,
        }
    }
}

/// One entrypoint to compare: the same function compiled two ways.
#[derive(Debug, Clone)]
pub struct Entrypoint {
    /// The name of the entrypoint, for the report.
    pub name: String,
    /// The reference (debug) build, serialized.
    pub reference_program: Vec<u8>,
    /// The other (release) build, serialized.
    pub other_program: Vec<u8>,
    /// The target: shapes, parameters, flags. Shared by both builds.
    pub target: Target,
    /// Example argument lists (curried values first), which run before generated solutions.
    /// Each accepted example is also run as a mutation ([`SolutionKind::Mutation`]).
    pub examples: Vec<Value>,
}

/// Runs one program on one solution and returns the outcome.
pub(crate) fn run_outcome(
    runner: &mut Runner,
    program: clvmr::NodePtr,
    arguments: &Value,
) -> RunOutcome {
    match runner.run(program, arguments) {
        Ok(output) => RunOutcome::Output(output),
        Err(rue_attack::RunFailure::Failed) => RunOutcome::Failed,
        Err(rue_attack::RunFailure::WrongShape) => RunOutcome::WrongShape,
        Err(rue_attack::RunFailure::MissingValue) => RunOutcome::MissingValue,
        Err(rue_attack::RunFailure::ResourceLimit) => RunOutcome::ResourceLimit,
        Err(rue_attack::RunFailure::CostExceeded) => RunOutcome::CostExceeded,
        Err(rue_attack::RunFailure::OutputTooLarge) => RunOutcome::OutputTooLarge,
    }
}

/// Integers that a guard on a curried value is likely to be about.
const EDGES: [i128; 8] = [
    0,
    -1,
    1,
    0x1_0000_0000_0000_0000,
    101,
    -1000,
    0xffff_ffff_ffff_ffff,
    1000,
];

/// The curried values of a run. Half of the runs have what an owner would choose, a quarter have
/// anything of the type, and a quarter have the same edge value for every integer, in turn, so
/// that none of the edges is left to chance.
fn curry(generator: &mut Generator<'_>, parameters: &[Parameter], run: u64) -> Vec<Value> {
    let side = if run.is_multiple_of(2) {
        Side::Owner
    } else {
        Side::Attacker
    };
    let edge = EDGES[(run / 4) as usize % EDGES.len()];
    parameters
        .iter()
        .map(|parameter| {
            if run % 4 == 1 && is_int(generator.shapes, parameter.shape) {
                Value::int(edge)
            } else {
                generator.typed(parameter.shape, side)
            }
        })
        .collect()
}

/// Whether the shape is an integer, looking through aliases.
fn is_int(shapes: &Shapes, mut shape: ShapeId) -> bool {
    for _ in 0..16 {
        match shapes.get(shape) {
            Shape::Atom(AtomShape::Int) => return true,
            Shape::Union(members) if members.len() == 1 => shape = members[0],
            _ => return false,
        }
    }
    false
}

/// Compares all entrypoints and returns a report.
pub fn compare(config: &CompareConfig, entrypoints: &[Entrypoint]) -> Result<Report, EvalErr> {
    let mut report = Report::new();

    for entrypoint in entrypoints {
        let ep_report = compare_entrypoint(config, entrypoint)?;
        report.entrypoints.push(ep_report);
    }

    Ok(report)
}

fn compare_entrypoint(
    config: &CompareConfig,
    entrypoint: &Entrypoint,
) -> Result<EntrypointReport, EvalErr> {
    let target = &entrypoint.target;
    let mut report = EntrypointReport::new(entrypoint.name.clone());

    let mut reference_runner = Runner::new(target.flags, config.max_cost);
    let mut other_runner = Runner::new(target.flags, config.max_cost);

    let reference_program = reference_runner.load(&entrypoint.reference_program)?;
    let other_program = other_runner.load(&entrypoint.other_program)?;

    let mut rng = Rng::new(config.seed);
    let attacker_keys: Vec<Vec<u8>> = public_keys(101, 4);

    let mut generator = Generator {
        shapes: &target.shapes,
        pool: Pool {
            hashes: (0..4).map(|_| rng.bytes(32)).collect(),
            attacker_keys: attacker_keys.clone(),
            owner_keys: public_keys(1, 4),
            amounts: vec![1000],
        },
        rng,
        pairs: 0,
    };

    let curried_count = target.curried();
    let curried_params = &target.parameters[..curried_count];
    let solution_params = &target.parameters[curried_count..];

    // Run examples first: argument lists (curried values first) that the puzzle is known to
    // accept. Each accepted example is also run as a mutation.
    for example in &entrypoint.examples {
        let spent_before = reference_runner.spent() + other_runner.spent();
        let ref_outcome = run_outcome(&mut reference_runner, reference_program, example);
        let other_outcome = run_outcome(&mut other_runner, other_program, example);
        let spent_after = reference_runner.spent() + other_runner.spent();
        let _ = spent_after.saturating_sub(spent_before);

        // Split the example into curried values and solution for the report
        let (curried, solution) = target
            .split(example)
            .unwrap_or((Vec::new(), example.clone()));

        record(
            &mut report.examples,
            &mut report.differences,
            &mut report.allowed,
            config.max_differences,
            &curried,
            &solution,
            &ref_outcome,
            &other_outcome,
            SolutionKind::Typed,
        );

        // If the reference accepted the example, also run a mutation of it
        if matches!(
            ref_outcome,
            RunOutcome::Output(_) | RunOutcome::OutputTooLarge
        ) {
            let mutated = generator.malform(&solution);
            let mutated_args = Target::arguments(&curried, &mutated);
            let ref_outcome2 = run_outcome(&mut reference_runner, reference_program, &mutated_args);
            let other_outcome2 = run_outcome(&mut other_runner, other_program, &mutated_args);
            let kind = if target.is_typed(&mutated) {
                SolutionKind::Typed
            } else {
                SolutionKind::Mutation
            };
            let counts = if kind == SolutionKind::Typed {
                &mut report.typed
            } else {
                &mut report.examples
            };
            record(
                counts,
                &mut report.differences,
                &mut report.allowed,
                config.max_differences,
                &curried,
                &mutated,
                &ref_outcome2,
                &other_outcome2,
                kind,
            );
        }
    }

    // An entrypoint without parameters runs once: there is only one solution
    if solution_params.is_empty() && curried_params.is_empty() {
        let arguments = Target::arguments(&[], &Value::nil());
        let spent_before = reference_runner.spent() + other_runner.spent();
        let ref_outcome = run_outcome(&mut reference_runner, reference_program, &arguments);
        let other_outcome = run_outcome(&mut other_runner, other_program, &arguments);
        let spent_after = reference_runner.spent() + other_runner.spent();
        let _ = spent_after.saturating_sub(spent_before);
        record(
            &mut report.typed,
            &mut report.differences,
            &mut report.allowed,
            config.max_differences,
            &[],
            &Value::nil(),
            &ref_outcome,
            &other_outcome,
            SolutionKind::Typed,
        );
        return Ok(report);
    }

    // Typed runs get the full budget when there are no malformed runs; otherwise the budget
    // is split evenly
    let (typed_budget, malformed_budget) = if config.malformed_runs == 0 {
        (config.max_total_cost, 0)
    } else {
        let half = config.max_total_cost / 2;
        (half, config.max_total_cost - half)
    };

    let mut typed_cost: u64 = 0;
    let mut malformed_cost: u64 = 0;
    let mut first_output: Option<Value> = None;

    // Typed solutions
    for run in 0..config.typed_runs {
        if typed_cost >= typed_budget {
            report.typed.inconclusive += 1;
            report.out_of_cost = true;
            break;
        }

        let curried = curry(&mut generator, curried_params, run);
        let values: Vec<Value> = solution_params
            .iter()
            .map(|parameter| generator.typed(parameter.shape, Side::Attacker))
            .collect();
        let solution = target.solution(values);
        let arguments = Target::arguments(&curried, &solution);

        let spent_before = reference_runner.spent() + other_runner.spent();
        let ref_outcome = run_outcome(&mut reference_runner, reference_program, &arguments);
        let other_outcome = run_outcome(&mut other_runner, other_program, &arguments);
        let spent_after = reference_runner.spent() + other_runner.spent();
        typed_cost = typed_cost.saturating_add(spent_after.saturating_sub(spent_before));

        // Track whether the reference returns different outputs
        if let RunOutcome::Output(ref output) = ref_outcome {
            match &first_output {
                None => first_output = Some(output.clone()),
                Some(first) if first != output => report.outputs_vary = true,
                _ => {}
            }
        }

        record(
            &mut report.typed,
            &mut report.differences,
            &mut report.allowed,
            config.max_differences,
            &curried,
            &solution,
            &ref_outcome,
            &other_outcome,
            SolutionKind::Typed,
        );
    }

    // Malformed solutions
    for run in 0..config.malformed_runs {
        if malformed_cost >= malformed_budget {
            report.malformed.inconclusive += 1;
            report.out_of_cost = true;
            break;
        }

        let curried = curry(&mut generator, curried_params, run);
        let values: Vec<Value> = solution_params
            .iter()
            .map(|parameter| generator.typed(parameter.shape, Side::Attacker))
            .collect();
        let base = target.solution(values);
        let solution = generator.malform(&base);
        let (kind, counts) = if target.is_typed(&solution) {
            (SolutionKind::Typed, &mut report.typed)
        } else {
            (SolutionKind::Malformed, &mut report.malformed)
        };
        let arguments = Target::arguments(&curried, &solution);

        let spent_before = reference_runner.spent() + other_runner.spent();
        let ref_outcome = run_outcome(&mut reference_runner, reference_program, &arguments);
        let other_outcome = run_outcome(&mut other_runner, other_program, &arguments);
        let spent_after = reference_runner.spent() + other_runner.spent();
        malformed_cost = malformed_cost.saturating_add(spent_after.saturating_sub(spent_before));

        record(
            counts,
            &mut report.differences,
            &mut report.allowed,
            config.max_differences,
            &curried,
            &solution,
            &ref_outcome,
            &other_outcome,
            kind,
        );
    }

    Ok(report)
}

#[allow(clippy::too_many_arguments)]
fn record(
    counts: &mut ClassCounts,
    differences: &mut Vec<Difference>,
    allowed: &mut Vec<Difference>,
    max_differences: usize,
    curried: &[Value],
    solution: &Value,
    reference: &RunOutcome,
    other: &RunOutcome,
    kind: SolutionKind,
) {
    let malformed = kind == SolutionKind::Malformed || kind == SolutionKind::Mutation;
    let verdict = compare_outcomes(reference, other, malformed);

    match verdict {
        Verdict::Same => {
            counts.same += 1;
            // "Same" includes both sides failing, where no output was compared. Count separately
            // the runs where both produced an output and the outputs were equal.
            if let (RunOutcome::Output(a), RunOutcome::Output(b)) = (reference, other)
                && a == b
            {
                counts.compared_equal += 1;
            }
        }
        Verdict::Different => {
            counts.different += 1;
            if differences.len() < max_differences {
                differences.push(Difference {
                    curried: curried.to_vec(),
                    solution: solution.clone(),
                    reference: reference.clone(),
                    other: other.clone(),
                    kind,
                });
            }
        }
        Verdict::AllowedDifference => {
            counts.allowed_difference += 1;
            if allowed.len() < max_differences {
                allowed.push(Difference {
                    curried: curried.to_vec(),
                    solution: solution.clone(),
                    reference: reference.clone(),
                    other: other.clone(),
                    kind,
                });
            }
        }
        Verdict::NotComparable => counts.not_comparable += 1,
        Verdict::Inconclusive => counts.inconclusive += 1,
    }

    match reference {
        RunOutcome::Output(_) | RunOutcome::OutputTooLarge => counts.accepted += 1,
        RunOutcome::Failed | RunOutcome::WrongShape | RunOutcome::MissingValue => {
            counts.refused += 1;
        }
        RunOutcome::CostExceeded | RunOutcome::ResourceLimit | RunOutcome::FunctionValue => {}
    }
}

#[cfg(test)]
mod tests {
    use clvmr::{Allocator, ClvmFlags, serde::node_to_bytes};

    use super::*;

    fn serialize(program: &Value) -> Vec<u8> {
        let mut allocator = Allocator::new();
        let node = program.to_node(&mut allocator).unwrap();
        node_to_bytes(&allocator, node).unwrap()
    }

    fn quote(value: Value) -> Value {
        Value::pair(Value::int(1), value)
    }

    /// An entrypoint of one integer, whose release build returns 1 and whose debug build also
    /// does unless the integer is below -1 and isn't -1000, where it takes the length of a
    /// pair. No typed solution is generated with such an integer, and a malformed one is.
    fn entrypoint() -> Entrypoint {
        let mut shapes = Shapes::default();
        let int = shapes.add(Shape::Atom(AtomShape::Int));

        // (a (i (all (> (q . -1) 2) (not (= 2 (q . -1000))))
        //       (q . (strlen (q . (1))))
        //       (q . (q . 1)))
        //    1)
        let below = Value::list([Value::int(21), quote(Value::int(-1)), Value::int(2)]);
        let unusual = Value::list([
            Value::int(32),
            Value::list([Value::int(9), Value::int(2), quote(Value::int(-1000))]),
        ]);
        let length = Value::list([Value::int(13), quote(Value::list([Value::int(1)]))]);
        let reference = Value::list([
            Value::int(2),
            Value::list([
                Value::int(3),
                Value::list([Value::int(34), below, unusual]),
                quote(length),
                quote(quote(Value::int(1))),
            ]),
            Value::int(1),
        ]);

        Entrypoint {
            name: "main".to_string(),
            reference_program: serialize(&reference),
            other_program: serialize(&quote(Value::int(1))),
            target: Target {
                program: Vec::new(),
                flags: ClvmFlags::empty(),
                parameters: vec![Parameter {
                    name: "amount".to_string(),
                    curried: false,
                    shape: int,
                }],
                spread: false,
                shapes,
            },
            examples: Vec::new(),
        }
    }

    #[test]
    fn a_malformed_solution_that_is_still_typed_gets_the_typed_rule() {
        let config = CompareConfig {
            malformed_runs: 1000,
            ..CompareConfig::default()
        };
        let report = compare(&config, &[entrypoint()]).unwrap();
        let entrypoint = &report.entrypoints[0];

        // The wrong shape on the debug side is excused where the solution is malformed, such
        // as a pair for the integer, and not where the integer is only another integer
        assert!(entrypoint.malformed.allowed_difference > 0);
        assert_eq!(entrypoint.malformed.different, 0);
        assert_eq!(entrypoint.typed.allowed_difference, 0);
        assert!(entrypoint.typed.different > 0);
        assert!(entrypoint.typed.total() > config.typed_runs);
        assert_eq!(
            entrypoint.typed.total() + entrypoint.malformed.total(),
            config.typed_runs + config.malformed_runs
        );

        assert!(report.has_unexplained_difference());
        for difference in &entrypoint.differences {
            assert_eq!(difference.kind, SolutionKind::Typed);
            assert_eq!(difference.reference, RunOutcome::WrongShape);
            assert_eq!(difference.other, RunOutcome::Output(Value::int(1)));
            let (items, end) = difference.solution.items();
            assert!(end.is_nil());
            assert!(matches!(items[..], [Value::Atom(_)]));
        }
    }

    #[test]
    fn the_solutions_that_are_generated_to_the_types_show_no_difference() {
        let config = CompareConfig {
            malformed_runs: 0,
            ..CompareConfig::default()
        };
        let report = compare(&config, &[entrypoint()]).unwrap();
        let entrypoint = &report.entrypoints[0];

        assert!(!report.has_unexplained_difference());
        assert_eq!(entrypoint.typed.same, config.typed_runs);
        assert_eq!(entrypoint.typed.accepted, config.typed_runs);
        assert_eq!(entrypoint.malformed.total(), 0);
    }
}
