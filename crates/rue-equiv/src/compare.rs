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
    /// How many malformed solutions to run per entrypoint.
    pub malformed_runs: u64,
    /// The most that one run may cost.
    pub max_cost: u64,
    /// The most that all runs together may cost, after which the comparison stops.
    pub max_total_cost: u64,
}

impl Default for CompareConfig {
    fn default() -> Self {
        Self {
            seed: 0,
            typed_runs: 64,
            malformed_runs: 64,
            max_cost: 50_000_000,
            max_total_cost: 10_000_000_000,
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
}

/// Runs one program on one solution and returns the outcome.
fn run_outcome(runner: &mut Runner, program: clvmr::NodePtr, arguments: &Value) -> RunOutcome {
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

    // Typed solutions
    for run in 0..config.typed_runs {
        if total_cost >= config.max_total_cost {
            report.typed.inconclusive += 1;
            break;
        }

        // Generate curried values (owner side) and solution values (attacker side)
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
        total_cost = total_cost.saturating_add(spent_after.saturating_sub(spent_before));

        record(
            &mut report.typed,
            &mut report.differences,
            &curried,
            &solution,
            &ref_outcome,
            &other_outcome,
            SolutionKind::Typed,
        );
    }

    // Malformed solutions: start from typed ones and malform them
    for run in 0..config.malformed_runs {
        if total_cost >= config.max_total_cost {
            report.malformed.inconclusive += 1;
            break;
        }

        let curried = curry(&mut generator, curried_params, run);
        let values: Vec<Value> = solution_params
            .iter()
            .map(|parameter| generator.typed(parameter.shape, Side::Attacker))
            .collect();
        let base = target.solution(values);
        let solution = generator.malform(&base);
        let arguments = Target::arguments(&curried, &solution);

        let spent_before = reference_runner.spent() + other_runner.spent();
        let ref_outcome = run_outcome(&mut reference_runner, reference_program, &arguments);
        let other_outcome = run_outcome(&mut other_runner, other_program, &arguments);
        let spent_after = reference_runner.spent() + other_runner.spent();
        total_cost = total_cost.saturating_add(spent_after.saturating_sub(spent_before));

        record(
            &mut report.malformed,
            &mut report.differences,
            &curried,
            &solution,
            &ref_outcome,
            &other_outcome,
            SolutionKind::Malformed,
        );
    }

    Ok(report)
}

fn record(
    counts: &mut ClassCounts,
    differences: &mut Vec<Difference>,
    curried: &[Value],
    solution: &Value,
    reference: &RunOutcome,
    other: &RunOutcome,
    kind: SolutionKind,
) {
    let malformed = kind == SolutionKind::Malformed;
    let verdict = compare_outcomes(reference, other, malformed);

    match verdict {
        Verdict::Same => counts.same += 1,
        Verdict::Different => {
            counts.different += 1;
            differences.push(Difference {
                curried: curried.to_vec(),
                solution: solution.clone(),
                reference: reference.clone(),
                other: other.clone(),
                kind,
            });
        }
        Verdict::AllowedDifference => counts.allowed_difference += 1,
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
