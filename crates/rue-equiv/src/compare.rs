//! The comparison engine: run both builds on generated solutions and compare.

use clvmr::error::EvalErr;
use rue_attack::{
    AtomShape, Generator, Parameter, Pool, Rng, Runner, Shape, ShapeId, Shapes, Side, Target,
    Value, public_keys,
};

use crate::{
    ClassCounts, Difference, EntrypointReport, Report, RunOutcome, SolutionKind, Verdict,
    relation::compare_outcomes, report::only_other_accepted,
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
    /// The most that all runs together may cost, after which the comparison stops. When both
    /// typed and malformed runs are requested, the budget is split evenly between them; when
    /// only one kind is requested, it gets the full budget.
    pub max_total_cost: u64,
    /// The most differences kept per entrypoint, and the most allowed ones in each direction.
    /// Later ones are counted, not kept.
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

    let mut total_cost: u64 = 0;
    let mut first_output: Option<Value> = None;

    // Run examples first: argument lists (curried values first) that the puzzle is known to
    // accept. Each accepted example is also run as a mutation. Examples are charged to the
    // budget.
    for example in &entrypoint.examples {
        if total_cost >= config.max_total_cost {
            report.out_of_cost = true;
            break;
        }

        let spent_before = reference_runner.spent() + other_runner.spent();
        let ref_outcome = run_outcome(&mut reference_runner, reference_program, example);
        let other_outcome = run_outcome(&mut other_runner, other_program, example);
        let spent_after = reference_runner.spent() + other_runner.spent();
        total_cost = total_cost.saturating_add(spent_after.saturating_sub(spent_before));

        // Track outputs_vary across all run kinds
        if let RunOutcome::Output(ref output) = ref_outcome {
            match &first_output {
                None => first_output = Some(output.clone()),
                Some(f) if f != output => report.outputs_vary = true,
                _ => {}
            }
        }

        // Split the example into curried values and solution. An example shorter than the
        // curried parameters is rejected: it would be checked against the wrong parameters.
        let Some((curried, solution)) = target.split(example) else {
            // Count it as malformed: the argument list doesn't match the parameter structure
            record(
                &mut report.examples,
                &mut report.differences,
                &mut report.allowed,
                config.max_differences,
                &[],
                example,
                &ref_outcome,
                &other_outcome,
                SolutionKind::Malformed,
            );
            continue;
        };

        // Classify the example by checking curried values and solution together
        let example_kind = if target.curried_are_typed(&curried) && target.is_typed(&solution) {
            SolutionKind::Typed
        } else {
            SolutionKind::Malformed
        };
        let counts = if example_kind == SolutionKind::Typed {
            &mut report.examples
        } else {
            &mut report.malformed
        };

        record(
            counts,
            &mut report.differences,
            &mut report.allowed,
            config.max_differences,
            &curried,
            &solution,
            &ref_outcome,
            &other_outcome,
            example_kind,
        );

        // If the reference accepted the example, also run a mutation of it
        if matches!(
            ref_outcome,
            RunOutcome::Output(_) | RunOutcome::OutputTooLarge
        ) {
            if total_cost >= config.max_total_cost {
                report.out_of_cost = true;
                break;
            }
            let mutated = generator.malform(&solution);
            let mutated_args = Target::arguments(&curried, &mutated);
            let spent_before = reference_runner.spent() + other_runner.spent();
            let ref_outcome2 = run_outcome(&mut reference_runner, reference_program, &mutated_args);
            let other_outcome2 = run_outcome(&mut other_runner, other_program, &mutated_args);
            let spent_after = reference_runner.spent() + other_runner.spent();
            total_cost = total_cost.saturating_add(spent_after.saturating_sub(spent_before));

            if let RunOutcome::Output(ref output) = ref_outcome2 {
                match &first_output {
                    None => first_output = Some(output.clone()),
                    Some(f) if f != output => report.outputs_vary = true,
                    _ => {}
                }
            }

            // Classify the mutation by what changed: parameters identical to the accepted
            // example count as typed, only changed ones go through matches. This avoids the
            // limitation that is_typed only accepts a quoted function value.
            let kind = if target.mutation_is_typed(&solution, &mutated) {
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

    // An entrypoint without parameters runs a few solutions, not just nil: a program that
    // returns its whole environment differs from one that returns a constant.
    if solution_params.is_empty() && curried_params.is_empty() {
        let solutions = [
            Value::nil(),
            Value::atom([0]),
            Value::int(1),
            Value::int(-1),
            Value::list([Value::int(1), Value::int(2)]),
        ];
        for solution in &solutions {
            if total_cost >= config.max_total_cost {
                report.out_of_cost = true;
                break;
            }
            let arguments = Target::arguments(&[], solution);
            let spent_before = reference_runner.spent() + other_runner.spent();
            let ref_outcome = run_outcome(&mut reference_runner, reference_program, &arguments);
            let other_outcome = run_outcome(&mut other_runner, other_program, &arguments);
            let spent_after = reference_runner.spent() + other_runner.spent();
            total_cost = total_cost.saturating_add(spent_after.saturating_sub(spent_before));

            if let RunOutcome::Output(ref output) = ref_outcome {
                match &first_output {
                    None => first_output = Some(output.clone()),
                    Some(f) if f != output => report.outputs_vary = true,
                    _ => {}
                }
            }

            record(
                &mut report.typed,
                &mut report.differences,
                &mut report.allowed,
                config.max_differences,
                &[],
                solution,
                &ref_outcome,
                &other_outcome,
                SolutionKind::Typed,
            );
        }
        return Ok(report);
    }

    // Budget split: typed runs get the full budget when there are no malformed runs, and
    // malformed runs get the full budget when there are no typed runs. Otherwise the budget
    // is split evenly. Unused budget from one kind is not passed to the other.
    let (typed_budget, malformed_budget) = if config.malformed_runs == 0 {
        (config.max_total_cost, 0)
    } else if config.typed_runs == 0 {
        (0, config.max_total_cost)
    } else {
        let half = config.max_total_cost / 2;
        (half, config.max_total_cost - half)
    };

    let mut typed_cost: u64 = 0;
    let mut malformed_cost: u64 = 0;

    // Typed solutions
    for run in 0..config.typed_runs {
        if typed_cost >= typed_budget {
            // Don't count a phantom inconclusive run: the run never happened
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

        if let RunOutcome::Output(ref output) = ref_outcome {
            match &first_output {
                None => first_output = Some(output.clone()),
                Some(f) if f != output => report.outputs_vary = true,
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
            // Don't count a phantom inconclusive run: the run never happened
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

        if let RunOutcome::Output(ref output) = ref_outcome {
            match &first_output {
                None => first_output = Some(output.clone()),
                Some(f) if f != output => report.outputs_vary = true,
                _ => {}
            }
        }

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
            let only_other = only_other_accepted(reference, other);
            counts.only_other_accepted += u64::from(only_other);
            // Those in one direction don't take the place of those in the other
            let kept = allowed
                .iter()
                .filter(|difference| difference.only_other_accepted() == only_other)
                .count();
            if kept < max_differences {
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
    use clvmr::ClvmFlags;

    use super::*;
    use crate::testing::{built, op, quote, serialize};

    /// Runs nothing but the examples.
    fn only_examples() -> CompareConfig {
        CompareConfig {
            typed_runs: 0,
            malformed_runs: 0,
            ..CompareConfig::default()
        }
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

    #[test]
    fn early_stop_does_not_count_a_phantom_run() {
        // When the budget runs out, no inconclusive run is counted for a run that never
        // happened.
        let config = CompareConfig {
            typed_runs: 1000,
            malformed_runs: 0,
            max_total_cost: 1, // Tiny budget: stops after the first run
            ..CompareConfig::default()
        };
        let report = compare(&config, &[entrypoint()]).unwrap();
        let ep = &report.entrypoints[0];
        // The total should be much less than 1000 (stopped early), and the inconclusive
        // count should not include a phantom run
        assert!(ep.typed.total() < 1000);
        assert!(ep.out_of_cost);
        // The inconclusive count should be 0 (no phantom run added on early stop)
        assert_eq!(ep.typed.inconclusive, 0);
    }

    #[test]
    fn a_program_without_parameters_that_reads_its_arguments_is_different() {
        // One returns its arguments and the other nil, which nil alone doesn't tell apart
        let entrypoint = built(&Value::int(1), &quote(Value::nil()), &[]);
        let report = compare(&CompareConfig::default(), &[entrypoint]).unwrap();
        let counts = report.entrypoints[0].typed;

        assert_eq!(counts.total(), 5);
        assert_eq!(counts.compared_equal, 1);
        assert_eq!(counts.different, 4);
    }

    #[test]
    fn one_kind_of_solution_gets_the_whole_budget() {
        // Every run costs the same, so the budget is a number of runs
        let constant = quote(Value::int(1));
        let entrypoint = built(&constant, &constant, &[(AtomShape::Int, false)]);
        let runs = |typed_runs, malformed_runs| {
            let config = CompareConfig {
                typed_runs,
                malformed_runs,
                max_total_cost: 10_000,
                ..CompareConfig::default()
            };
            let report = compare(&config, std::slice::from_ref(&entrypoint)).unwrap();
            let report = &report.entrypoints[0];
            assert!(report.out_of_cost);
            report.typed.total() + report.malformed.total()
        };

        let typed = runs(100_000, 0);
        assert!(typed > 10);
        assert_eq!(runs(0, 100_000), typed);
        // Each half may go over by a run
        assert!(runs(100_000, 100_000).abs_diff(typed) <= 1);
    }

    #[test]
    fn examples_count_towards_the_budget() {
        let constant = quote(Value::int(1));
        let mut entrypoint = built(&constant, &constant, &[(AtomShape::Int, false)]);
        entrypoint.examples = vec![Value::list([Value::int(5)]); 10];
        let config = CompareConfig {
            max_total_cost: 1,
            ..only_examples()
        };
        let report = compare(&config, &[entrypoint]).unwrap();
        let report = &report.entrypoints[0];

        assert!(report.out_of_cost);
        assert_eq!(
            report.typed.total() + report.malformed.total() + report.examples.total(),
            1
        );
    }

    #[test]
    fn an_example_with_an_ill_typed_curried_value_is_malformed() {
        let constant = quote(Value::int(1));
        let mut entrypoint = built(
            &constant,
            &constant,
            &[(AtomShape::Int, true), (AtomShape::Int, false)],
        );
        let pair = Value::list([Value::int(1)]);

        for (curried, malformed) in [(Value::int(3), 0), (pair, 1)] {
            entrypoint.examples = vec![Value::list([curried, Value::int(7)])];
            let report = compare(&only_examples(), std::slice::from_ref(&entrypoint)).unwrap();
            assert_eq!(report.entrypoints[0].malformed.total(), malformed);
        }
    }

    #[test]
    fn changing_only_an_integer_of_an_example_with_a_real_function_is_typed() {
        // The other side takes the length of a pair if the integer, which is after the function,
        // is above 5: excused on a malformed solution, and a difference on a typed one
        let length = op(13, [quote(Value::list([Value::int(1)]))]);
        let other = op(
            2,
            [
                op(
                    3,
                    [
                        op(21, [Value::int(5), quote(Value::int(5))]),
                        quote(length),
                        quote(quote(Value::int(1))),
                    ],
                ),
                Value::int(1),
            ],
        );
        let mut entrypoint = built(&quote(Value::int(1)), &other, &[(AtomShape::Int, false)]);
        let int = entrypoint.target.parameters[0].shape;
        let function = entrypoint.target.shapes.add(Shape::Function(int));
        entrypoint.target.parameters.insert(
            0,
            Parameter {
                name: "function".to_string(),
                curried: false,
                shape: function,
            },
        );
        // A function that isn't quoted, as a real inner puzzle isn't
        entrypoint.examples = vec![Value::list([
            op(16, [quote(Value::int(1)), quote(Value::int(2))]),
            Value::int(5),
        ])];

        let found: u64 = (0..50)
            .map(|seed| {
                let config = CompareConfig {
                    seed,
                    ..only_examples()
                };
                let report = compare(&config, std::slice::from_ref(&entrypoint)).unwrap();
                report.entrypoints[0].typed.different
            })
            .sum();
        assert!(found > 0);
    }

    #[test]
    fn outputs_vary_whatever_kind_of_solution_shows_it() {
        let vary = |program: &Value, config: CompareConfig| {
            let mut entrypoint = built(program, program, &[(AtomShape::Int, false)]);
            entrypoint.examples = vec![Value::list([Value::int(1)]), Value::list([Value::int(2)])];
            if config.typed_runs + config.malformed_runs > 0 {
                entrypoint.examples.clear();
            }
            compare(&config, &[entrypoint]).unwrap().entrypoints[0].outputs_vary
        };
        let typed = CompareConfig {
            malformed_runs: 0,
            ..CompareConfig::default()
        };
        let malformed = CompareConfig {
            typed_runs: 0,
            ..CompareConfig::default()
        };

        for config in [typed, malformed, only_examples()] {
            assert!(vary(&Value::int(1), config));
            assert!(!vary(&quote(Value::int(1)), config));
        }
        // Without parameters too
        let entrypoint = built(&Value::int(1), &Value::int(1), &[]);
        assert!(compare(&typed, &[entrypoint]).unwrap().entrypoints[0].outputs_vary);
    }

    #[test]
    fn never_accepted_considers_all_run_kinds() {
        let parameters = [(AtomShape::Int, false)];
        let constant = quote(Value::int(1));
        let raise = op(8, []);
        let mut accepted = built(&constant, &constant, &parameters);
        accepted.examples = vec![Value::list([Value::int(1)])];
        let mut refused = built(&raise, &raise, &parameters);
        refused.name = "refused".to_string();
        let malformed = CompareConfig {
            typed_runs: 0,
            ..CompareConfig::default()
        };

        for config in [CompareConfig::default(), malformed, only_examples()] {
            let report = compare(&config, &[accepted.clone(), refused.clone()]).unwrap();
            assert_eq!(report.never_accepted(), ["refused"]);
        }
    }

    #[test]
    fn allowed_differences_in_one_direction_do_not_hide_the_other() {
        let accepted = RunOutcome::Output(Value::int(1));
        let mut counts = ClassCounts::default();
        let (mut differences, mut allowed) = (Vec::new(), Vec::new());
        let mut run = |reference: &RunOutcome, other: &RunOutcome| {
            record(
                &mut counts,
                &mut differences,
                &mut allowed,
                2,
                &[],
                &Value::nil(),
                reference,
                other,
                SolutionKind::Malformed,
            );
        };
        for _ in 0..5 {
            run(&accepted, &RunOutcome::WrongShape);
        }
        for _ in 0..3 {
            run(&RunOutcome::WrongShape, &accepted);
        }

        assert_eq!(counts.allowed_difference, 8);
        assert_eq!(counts.only_other_accepted, 3);
        let kept: Vec<bool> = allowed
            .iter()
            .map(Difference::only_other_accepted)
            .collect();
        assert_eq!(kept, [false, false, true, true]);
        assert!(differences.is_empty());
    }
}
