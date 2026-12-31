//! `rue equiv`: checks whether two programs behave the same on generated solutions.
//!
//! Each side is a `.rue` source file or a hex file. At least one side must be source, so that
//! the parameter types are known. If both are, their parameters must have the same types, since
//! the solutions are generated to them: with only one side's types, what the other side does with
//! the rest of its own wouldn't be compared. The types of a hex file are assumed to be those of the
//! source it's compared with.
//!
//! The first side is the reference: what it accepts, the other must accept with the same output;
//! what it refuses, the other must refuse. With `--malformed`, there's one exception, since the
//! optimizer trusts the declared types: on a solution that doesn't match them, the other side may
//! fail because of a value of the wrong shape where the reference accepts it. Such runs are
//! counted and shown, but aren't a difference.
//!
//! Exit codes:
//! - 0: no difference was found.
//! - 1: there's a difference, which is shown with a solution. It means nothing else.
//! - 2: the call was wrong: a side can't be read or compiled, or the sides can't be compared.
//! - 3: too little was compared to tell: no run where both sides returned the same output, or
//!   fewer of them than of inconclusive runs, such as those that ran out of cost.

use std::{collections::HashSet, path::Path, process};

use anyhow::Result;
use clap::{Parser, value_parser};
use clvmr::{
    Allocator,
    serde::{node_from_bytes, node_to_bytes},
};
use rue_attack::{Shape, ShapeId, Shapes, Target};
use rue_compiler::{Compiler, normalize_path};
use rue_equiv::{
    ClassCounts, CompareConfig, Difference, Entrypoint, EntrypointReport, RunOutcome, SolutionKind,
    compare,
};
use rue_hir::{Symbol, SymbolId};
use rue_lir::ClvmTarget;

use crate::{
    BUDGET_RAN_OUT, FormatArgs, LintArgs, LoadedProject, REFUSED, TargetArgs, as_wrong_call,
    diagnostic_error, load_project,
    replay::{ReplayProgram, replay, text},
    wrong_call,
};

/// How many differences are shown.
const SHOWN: usize = 3;

/// With fewer runs than this whose outputs were compared, the result says so.
const FEW_RUNS: u64 = 20;

#[derive(Debug, Parser)]
pub struct EquivArgs {
    /// The reference program: a .rue file or a hex file
    reference: String,
    /// The program to compare against: a .rue file or a hex file
    other: String,
    /// Compare this export instead of `main` (source sides only)
    #[clap(short, long)]
    export: Option<String>,
    /// How many solutions to run
    #[clap(long, default_value_t = 2000, value_parser = value_parser!(u64).range(1..))]
    runs: u64,
    /// What the random choices are made from
    #[clap(long, default_value_t = 0)]
    seed: u64,
    /// Also run malformed solutions (solutions that don't match the declared types)
    #[clap(long)]
    malformed: bool,
    /// The maximum cost of one run
    #[clap(
        long,
        default_value_t = 50_000_000,
        value_parser = value_parser!(u64).range(1..)
    )]
    max_cost: u64,
    /// The maximum total cost of all runs
    #[clap(
        long,
        default_value_t = 10_000_000_000,
        value_parser = value_parser!(u64).range(1..)
    )]
    max_total_cost: u64,
    #[clap(flatten)]
    pub(crate) target: TargetArgs,
    #[clap(flatten)]
    lints: LintArgs,
    #[clap(flatten)]
    pub(crate) format: FormatArgs,
}

/// A loaded side.
struct Side {
    /// The serialized program.
    program: Vec<u8>,
    replay: ReplayProgram,
    /// What's known of a `.rue` source file, and not of a hex file.
    source: Option<Source>,
}

struct Source {
    name: String,
    /// The parameters as they're declared, to show them.
    signature: String,
    target: Target,
    clvm_target: ClvmTarget,
}

/// The name and the parameters of the function.
fn signature(ctx: &mut Compiler, name: &str, function: SymbolId) -> String {
    let Symbol::Function(function) = ctx.symbol(function).clone() else {
        return name.to_string();
    };
    let last = function.parameters.len().saturating_sub(1);
    let mut parameters = Vec::new();
    for (index, &parameter) in function.parameters.iter().enumerate() {
        let Symbol::Parameter(parameter) = ctx.symbol(parameter).clone() else {
            continue;
        };
        let spread = if index == last && !function.nil_terminated {
            "..."
        } else {
            ""
        };
        let parameter_name = parameter
            .name
            .map_or_else(|| "_".to_string(), |name| name.text().to_string());
        let ty = ctx.type_name(parameter.ty);
        parameters.push(format!("{spread}{parameter_name}: {ty}"));
    }
    format!("{name}({})", parameters.join(", "))
}

/// Loads a `.rue` source file through `load_project`, which handles `Rue.toml`, imports,
/// version pins and diagnostics, and compiles the entrypoint (`main` or `--export`).
///
/// `exit_on_error` is `false` so that compile errors return an error (which `equiv` maps to
/// exit code 2) instead of exiting with code 1 directly.
fn load_source_side(args: &EquivArgs, path: &str) -> Result<Side> {
    let LoadedProject {
        entrypoint,
        mut ctx,
        tree,
        base_path,
        ..
    } = load_project(
        Some(path),
        false,
        &args.lints,
        args.target,
        args.format.format,
        false,
        false,
    )?;

    let mut allocator = Allocator::new();
    let p = Path::new(path);
    let kind = if p.is_dir() {
        normalize_path(&entrypoint.join("main.rue"))?
    } else {
        normalize_path(p)?
    };

    let (name, symbol, program_ptr) = if let Some(export) = &args.export {
        let Some(export) = tree
            .exports(
                &mut ctx,
                &mut allocator,
                Some(&kind),
                Some(export),
                &base_path,
            )
            .map_err(|error| diagnostic_error(error, &base_path, args.format.format))?
            .into_iter()
            .next()
        else {
            return Err(wrong_call(format!("Export `{export}` not found")));
        };
        (export.name, export.symbol, export.ptr)
    } else {
        let main = tree
            .find(&kind)
            .and_then(|file| ctx.scope(ctx.module(file.module).scope).symbol("main"));
        let program = tree
            .main(&mut ctx, &mut allocator, &kind, base_path.clone())
            .map_err(|error| diagnostic_error(error, &base_path, args.format.format))?;
        let (Some(main), Some(program)) = (main, program) else {
            return Err(wrong_call(
                "No `main` function found (you can specify an entrypoint with `--export`)",
            ));
        };
        ("main".to_string(), main, program)
    };

    let Some(function) = rue_attack::entrypoint_function(&ctx, symbol) else {
        return Err(wrong_call(format!("`{name}` isn't a function")));
    };

    let clvm_target = ctx.target();
    let program = node_to_bytes(&allocator, program_ptr)?;
    let Some(target) = Target::new(&mut ctx, function, program.clone(), clvm_target.flags()) else {
        return Err(wrong_call(format!("`{name}` isn't a function")));
    };

    Ok(Side {
        program,
        replay: ReplayProgram::Source {
            file: path.to_string(),
            export: args.export.clone(),
        },
        source: Some(Source {
            signature: signature(&mut ctx, &name, function),
            name,
            target,
            clvm_target,
        }),
    })
}

/// Loads a hex file as the serialized program, validating that it parses as CLVM.
/// Whitespace (including the line breaks of `rue build --split`) is stripped.
fn load_hex_side(path: &str) -> Result<Side> {
    let text = std::fs::read_to_string(path)
        .map_err(|e| wrong_call(format!("Cannot read `{path}`: {e}")))?;
    // Strip all whitespace, so that the line breaks of `rue build --split` are accepted
    let hex_str: String = text.chars().filter(|c| !c.is_whitespace()).collect();
    let hex_str = hex_str.strip_prefix("0x").unwrap_or(&hex_str);
    let program =
        hex::decode(hex_str).map_err(|e| wrong_call(format!("Invalid hex in `{path}`: {e}")))?;
    // Validate that the bytes parse as CLVM, so that an invalid program is a wrong call
    // (exit 2) and not a difference (exit 1) discovered during the comparison.
    let mut allocator = Allocator::new();
    node_from_bytes(&mut allocator, &program)
        .map_err(|e| wrong_call(format!("Invalid CLVM in `{path}`: {e}")))?;
    Ok(Side {
        program,
        replay: ReplayProgram::Hex {
            file: path.to_string(),
            // The shell leaves out the line breaks at the end itself
            plain: text.trim_end_matches('\n') == hex_str,
        },
        source: None,
    })
}

/// Loads one side: a `.rue` source file (compiled) or a hex file (read as bytes).
fn load_side(args: &EquivArgs, path: &str) -> Result<Side> {
    let p = Path::new(path);
    if p.extension().is_some_and(|ext| ext == "rue") {
        // An exit code of 1 is only a difference
        load_source_side(args, path).map_err(|error| as_wrong_call(error, path))
    } else {
        load_hex_side(path)
    }
}

/// Whether the shape contains a function type anywhere inside it, walking through pairs,
/// unions (which wrap every alias and struct in a one-member union) and function return types.
/// A visited set prevents infinite recursion on recursive types.
fn shape_has_function(shapes: &Shapes, shape_id: ShapeId, visited: &mut HashSet<ShapeId>) -> bool {
    if !visited.insert(shape_id) {
        return false;
    }
    match shapes.get(shape_id) {
        Shape::Function(_) => true,
        Shape::Pair(first, rest) => {
            shape_has_function(shapes, *first, visited)
                || shape_has_function(shapes, *rest, visited)
        }
        Shape::Union(members) => members
            .iter()
            .any(|member| shape_has_function(shapes, *member, visited)),
        Shape::Any | Shape::Never | Shape::Atom(_) => false,
    }
}

/// The names of parameters whose type contains a function anywhere inside it. A generated
/// function value returns a value of its result type and ignores its arguments, so a difference
/// that only shows when the function is called with particular arguments isn't found.
fn function_parameters(target: &Target) -> Vec<String> {
    let mut visited = HashSet::new();
    target
        .parameters
        .iter()
        .filter(|parameter| {
            visited.clear();
            shape_has_function(&target.shapes, parameter.shape, &mut visited)
        })
        .map(|parameter| parameter.name.clone())
        .collect()
}

/// A one-line summary of a run outcome.
fn outcome_summary(outcome: &RunOutcome) -> String {
    match outcome {
        RunOutcome::Output(value) => format!("output {}", text(value)),
        RunOutcome::Failed => "failed".to_string(),
        RunOutcome::WrongShape => "wrong shape (operator got a pair for an atom)".to_string(),
        RunOutcome::MissingValue => "missing value (read past the end)".to_string(),
        RunOutcome::ResourceLimit => "resource limit".to_string(),
        RunOutcome::CostExceeded => "cost exceeded".to_string(),
        RunOutcome::OutputTooLarge => "output too large".to_string(),
        RunOutcome::FunctionValue => "function value".to_string(),
    }
}

/// What's needed to show a difference.
struct Witnesses<'a> {
    args: &'a EquivArgs,
    clvm_target: ClvmTarget,
    /// The names of the parameters, of which the curried ones come first.
    parameter_names: Vec<String>,
    reference: ReplayProgram,
    other: ReplayProgram,
}

impl Witnesses<'_> {
    /// Prints the first differences: the curried values by name, the solution, what each side did,
    /// and the commands that run each side again.
    fn print<'d>(&self, differences: impl Iterator<Item = &'d Difference>) {
        for difference in differences.take(SHOWN) {
            let kind = match difference.kind {
                SolutionKind::Typed => "typed",
                SolutionKind::Malformed => "malformed",
                SolutionKind::Mutation => "mutated",
            };
            println!("  {kind} solution");
            for (name, value) in self.parameter_names.iter().zip(&difference.curried) {
                println!("    curried {name} = {}", text(value));
            }
            println!("    solution: {}", text(&difference.solution));
            let arguments = Target::arguments(&difference.curried, &difference.solution);
            for (label, program, outcome) in [
                ("reference", &self.reference, &difference.reference),
                ("other", &self.other, &difference.other),
            ] {
                println!("    {label}: {}", outcome_summary(outcome));
                println!(
                    "      replay: {}",
                    replay(program, self.args.target, self.clvm_target, &arguments)
                );
            }
        }
    }
}

/// The counts of every kind of solution together.
fn total(report: &EntrypointReport, count: impl Fn(&ClassCounts) -> u64) -> u64 {
    count(&report.typed) + count(&report.malformed) + count(&report.examples)
}

/// The source that the solutions are generated from, which is the reference's if it has one. It
/// fails if there's none, or if the two sides can't be compared.
fn common_source(reference: Option<Source>, other: Option<Source>) -> Result<Source> {
    let (reference, other) = match (reference, other) {
        (Some(reference), Some(other)) => (reference, other),
        (Some(source), None) | (None, Some(source)) => return Ok(source),
        (None, None) => {
            return Err(wrong_call(
                "Both sides are hex files. At least one side must be a .rue source file so that \
                 the parameter types are known.",
            ));
        }
    };

    if !reference.target.has_same_types(&other.target) {
        let hint = if reference.signature == other.signature {
            "\nA type with the same name is declared differently in each."
        } else {
            ""
        };
        return Err(wrong_call(format!(
            "The parameters of the two sides have different types, so they can't be compared on \
             the same solutions:\n  reference: {}\n  other: {}{hint}",
            reference.signature, other.signature
        )));
    }

    Ok(reference)
}

/// Compares the programs, prints the result, and returns the exit code.
fn run(args: &EquivArgs) -> Result<u8> {
    let reference = load_side(args, &args.reference)?;
    let other = load_side(args, &args.other)?;

    // Which flags the programs are run with would depend on the order of the sides. It's checked
    // even if the programs are the same, since they can behave differently with other flags.
    if let (Some(source), Some(other)) = (&reference.source, &other.source) {
        let (flags, other_flags) = (source.clvm_target.flags(), other.clvm_target.flags());
        if flags != other_flags {
            return Err(wrong_call(format!(
                "The two sides are compiled with different CLVM flags (reference: {flags:?}, other: {other_flags:?}). \
                 Pass `--operand-limits`, `--no-operand-limits` or `--hard-fork-2`, which apply to both, or set the same ones in each project's Rue.toml."
            )));
        }
    }

    if reference.program == other.program {
        println!("identical");
        return Ok(0);
    }

    let source = common_source(reference.source, other.source)?;

    let function_parameters = function_parameters(&source.target);
    let caveat = (!function_parameters.is_empty()).then(|| {
        let names = function_parameters
            .iter()
            .map(|name| format!("`{name}`"))
            .collect::<Vec<_>>()
            .join(", ");
        format!(
            "note: parameter(s) {names} have a function type somewhere inside: generated function values ignore their arguments, so differences that only show when the function is called may not be found"
        )
    });
    if let Some(caveat) = &caveat {
        eprintln!("{caveat}");
    }

    let config = CompareConfig {
        seed: args.seed,
        typed_runs: args.runs,
        malformed_runs: if args.malformed { args.runs } else { 0 },
        max_cost: args.max_cost,
        max_total_cost: args.max_total_cost,
        max_differences: 16,
    };
    let witnesses = Witnesses {
        args,
        clvm_target: source.clvm_target,
        parameter_names: source
            .target
            .parameters
            .iter()
            .map(|parameter| parameter.name.clone())
            .collect(),
        reference: reference.replay,
        other: other.replay,
    };
    let entrypoint = Entrypoint {
        name: source.name,
        reference_program: reference.program,
        other_program: other.program,
        target: source.target,
        examples: Vec::new(),
    };

    let report = compare(&config, &[entrypoint])
        .map_err(|error| wrong_call(format!("couldn't load a program: {error}")))?;

    Ok(print_report(
        &report.entrypoints[0],
        &witnesses,
        caveat.as_deref(),
    ))
}

/// Prints the result, and returns the exit code.
fn print_report(report: &EntrypointReport, witnesses: &Witnesses<'_>, caveat: Option<&str>) -> u8 {
    let runs = total(report, ClassCounts::total);
    let accepted = total(report, |counts| counts.accepted);
    let inconclusive = total(report, |counts| counts.inconclusive);
    let compared_equal = total(report, |counts| counts.compared_equal);
    let different = total(report, |counts| counts.different);
    let only_other_accepted = total(report, |counts| counts.only_other_accepted);
    let allowed = total(report, |counts| counts.allowed_difference) - only_other_accepted;

    let inconclusive_summary = if inconclusive > 0 {
        format!(", {inconclusive} inconclusive")
    } else {
        String::new()
    };
    let stopped = if report.out_of_cost {
        ", stopped at `--max-total-cost`"
    } else {
        ""
    };
    let summary = format!(
        "{runs} runs, {accepted} accepted, {compared_equal} compared equal{inconclusive_summary}{stopped}"
    );

    if allowed > 0 || witnesses.args.malformed {
        println!(
            "allowed: {allowed} malformed solution(s) that the reference accepted, and that the other side refused because of a value of the wrong shape"
        );
        witnesses.print(
            report
                .allowed
                .iter()
                .filter(|difference| !difference.only_other_accepted()),
        );
    }

    if different > 0 {
        println!("different: {different} difference(s) found ({summary})");
        witnesses.print(report.differences.iter());
    }

    // The engine allows these, since a release build may leave out an operation that the debug
    // build fails on. Between two programs, it's a solution that only one of them refuses.
    if only_other_accepted > 0 {
        println!(
            "different: the other side accepted {only_other_accepted} malformed solution(s) that the reference refused ({summary})"
        );
        witnesses.print(
            report
                .allowed
                .iter()
                .filter(|difference| difference.only_other_accepted()),
        );
    }

    if different > 0 || only_other_accepted > 0 {
        return REFUSED;
    }

    // Runs where both sides failed, or where both outputs were too large to read, agree without
    // an output that was compared
    if compared_equal == 0 {
        println!("not checked: no run compared two outputs and found them equal ({summary})");
        return BUDGET_RAN_OUT;
    }

    if inconclusive > compared_equal {
        println!("not checked: inconclusive runs outnumber equal ones ({summary})");
        return BUDGET_RAN_OUT;
    }

    println!("same: no difference found ({summary})");

    // Without parameters there's nothing more to try
    if !witnesses.parameter_names.is_empty() && compared_equal < FEW_RUNS {
        println!(
            "note: this rests on only {compared_equal} run(s) that returned an output, so it says little; `--runs`, `--seed` and `--max-total-cost` can change how many there are"
        );
    }
    if let Some(caveat) = caveat {
        println!("{caveat}");
    }
    0
}

pub fn equiv(args: &EquivArgs) -> Result<()> {
    let code = run(args)?;
    if code != 0 {
        process::exit(i32::from(code));
    }
    Ok(())
}
