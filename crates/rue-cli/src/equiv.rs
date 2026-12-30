//! `rue equiv`: checks whether two programs behave the same on generated solutions.
//!
//! Each side is a `.rue` source file or a hex file. At least one side must be source, so that
//! the parameter types are known. The first side is the reference: what it accepts, the other
//! must accept with the same output; what it refuses, the other must refuse.
//!
//! Exit codes: 0 no difference found, 1 a difference with its witness, 2 wrong call (including
//! compile errors and invalid hex), 3 nothing checked (no run compared two outputs and found
//! them equal).

use std::{collections::HashSet, path::Path, process};

use anyhow::Result;
use clap::{Parser, value_parser};
use clvmr::{
    Allocator, ClvmFlags,
    serde::{node_from_bytes, node_to_bytes},
};
use rue_attack::{Shape, ShapeId, Shapes, Target, Value};
use rue_clvm::disassemble_value;
use rue_compiler::normalize_path;
use rue_equiv::{CompareConfig, Difference, Entrypoint, RunOutcome, compare};
use rue_hir::SymbolId;

use crate::{
    FormatArgs, LintArgs, LoadedProject, TargetArgs, diagnostic_error, load_project, wrong_call,
};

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
    target: TargetArgs,
    #[clap(flatten)]
    lints: LintArgs,
    #[clap(flatten)]
    pub(crate) format: FormatArgs,
}

/// A loaded side: the serialized program, and for a source side what's needed to build a
/// `Target` from it.
enum Side {
    /// A `.rue` source file, compiled through `load_project` so that `Rue.toml`, imports and
    /// version pins are handled.
    Source {
        program: Vec<u8>,
        ctx: Box<rue_compiler::Compiler>,
        function: SymbolId,
        flags: ClvmFlags,
        name: String,
    },
    /// A hex file, read as bytes and validated as CLVM.
    Hex { program: Vec<u8> },
}

impl Side {
    fn program(&self) -> &[u8] {
        match self {
            Side::Source { program, .. } => program,
            Side::Hex { program } => program,
        }
    }

    fn flags(&self) -> Option<ClvmFlags> {
        match self {
            Side::Source { flags, .. } => Some(*flags),
            Side::Hex { .. } => None,
        }
    }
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

    let flags = ctx.target().flags();
    let program = node_to_bytes(&allocator, program_ptr)?;

    Ok(Side::Source {
        program,
        ctx: Box::new(ctx),
        function,
        flags,
        name,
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
    Ok(Side::Hex { program })
}

/// Loads one side: a `.rue` source file (compiled) or a hex file (read as bytes).
fn load_side(args: &EquivArgs, path: &str) -> Result<Side> {
    let p = Path::new(path);
    if p.extension().is_some_and(|ext| ext == "rue") {
        load_source_side(args, path)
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

/// The value as CLVM text, which doesn't recurse along lists the way `Debug` does.
fn text(value: &Value) -> String {
    let mut allocator = Allocator::new();
    match value.to_node(&mut allocator) {
        Ok(node) => disassemble_value(&allocator, node),
        Err(error) => format!("<{error}>"),
    }
}

/// The value as serialized hex.
fn hex_of(value: &Value) -> String {
    let mut allocator = Allocator::new();
    value
        .to_node(&mut allocator)
        .ok()
        .and_then(|node| node_to_bytes(&allocator, node).ok())
        .map(hex::encode)
        .unwrap_or_default()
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

/// What's needed from the target to print a witness, extracted before the target is moved into
/// the entrypoint.
struct WitnessInfo {
    /// Parameter names, for labelling curried values.
    parameter_names: Vec<String>,
}

impl WitnessInfo {
    fn from_target(target: &Target) -> Self {
        Self {
            parameter_names: target.parameters.iter().map(|p| p.name.clone()).collect(),
        }
    }
}

/// Prints one difference witness, with curried values by parameter name, the solution and the
/// full arguments as CLVM text, and a replay command for the reference program.
fn print_difference(
    label: &str,
    diff: &Difference,
    info: &WitnessInfo,
    reference_file: &str,
    export: Option<&str>,
    hard_fork_2: bool,
) {
    println!("  {label}");
    for (i, value) in diff.curried.iter().enumerate() {
        let name = info
            .parameter_names
            .get(i)
            .map_or_else(|| format!("#{i}"), Clone::clone);
        println!("    curried {name} = {}", text(value));
    }
    println!("    solution: {}", text(&diff.solution));
    let arguments = Target::arguments(&diff.curried, &diff.solution);
    println!("    arguments: {}", text(&arguments));
    println!("    reference: {}", outcome_summary(&diff.reference));
    println!("    other: {}", outcome_summary(&diff.other));
    // A replay command for the reference side: build the program and run it with the arguments.
    let export_flag = export.map_or_else(String::new, |e| format!(" --export {e}"));
    let hf2_flag = if hard_fork_2 { " --hard-fork-2" } else { "" };
    let args_hex = hex_of(&arguments);
    println!(
        "    replay: rue debug{hf2_flag} -x \"$(rue build -x {reference_file}{export_flag}{hf2_flag})\" {args_hex}"
    );
}

pub fn equiv(args: &EquivArgs) -> Result<()> {
    let ref_side = load_side(args, &args.reference)?;
    let other_side = load_side(args, &args.other)?;

    // When both sides are source, their CLVM flags must match. Otherwise which flags the
    // comparison runs with depends on which side the target is built from, and the result
    // depends on argument order. This is checked before the `identical` shortcut because even
    // identical bytes can behave differently under different flags.
    if let (Some(ref_flags), Some(other_flags)) = (ref_side.flags(), other_side.flags())
        && ref_flags != other_flags
    {
        return Err(wrong_call(format!(
            "The two sides are compiled with different CLVM flags (reference: {ref_flags:?}, other: {other_flags:?}). \
             Pass the same `--operand-limits` / `--hard-fork-2` flags for both, or set them in each project's Rue.toml."
        )));
    }

    let ref_program = ref_side.program().to_vec();
    let other_program = other_side.program().to_vec();

    // Equal programs are identical: no search needed
    if ref_program == other_program {
        println!("identical");
        process::exit(0);
    }

    // Build the target from whichever side is source (the reference first). Both hex is a
    // wrong call: without a source side the parameter types are unknown.
    let (mut ctx, function, flags, name, reference_program, other_program) = match (
        ref_side, other_side,
    ) {
        (
            Side::Source {
                program,
                ctx,
                function,
                flags,
                name,
            },
            other,
        ) => {
            let other_program = other.program().to_vec();
            (ctx, function, flags, name, program, other_program)
        }
        (
            reference,
            Side::Source {
                program,
                ctx,
                function,
                flags,
                name,
            },
        ) => {
            let ref_program = reference.program().to_vec();
            (ctx, function, flags, name, ref_program, program)
        }
        (Side::Hex { .. }, Side::Hex { .. }) => {
            return Err(wrong_call(
                "Both sides are hex files. At least one side must be a .rue source file so that \
                     the parameter types are known.",
            ));
        }
    };

    let Some(target) = Target::new(&mut ctx, function, reference_program.clone(), flags) else {
        return Err(wrong_call(format!("`{name}` isn't a function")));
    };

    let hard_fork_2 = ctx.target().hard_fork_2;

    // Extract what's needed for printing witnesses before the target is moved into the
    // entrypoint.
    let witness_info = WitnessInfo::from_target(&target);

    // Warn about function-typed parameters, walking the whole shape graph (aliases and structs
    // are wrapped in one-member unions, so a bare `Shape::Function` match misses most real
    // cases).
    let fn_params = function_parameters(&target);
    let fn_caveat = if fn_params.is_empty() {
        String::new()
    } else {
        let names = fn_params
            .iter()
            .map(|name| format!("`{name}`"))
            .collect::<Vec<_>>()
            .join(", ");
        format!(
            "note: parameter(s) {names} have a function type somewhere inside: generated function values ignore their arguments, so differences that only show when the function is called may not be found"
        )
    };
    if !fn_caveat.is_empty() {
        eprintln!("{fn_caveat}");
    }

    let config = CompareConfig {
        seed: args.seed,
        typed_runs: args.runs,
        malformed_runs: if args.malformed { args.runs } else { 0 },
        max_cost: args.max_cost,
        max_total_cost: args.max_total_cost,
        max_differences: 16,
    };

    let entrypoint = Entrypoint {
        name: name.clone(),
        reference_program,
        other_program,
        target,
        examples: Vec::new(),
    };

    let report = compare(&config, &[entrypoint])
        .map_err(|error| wrong_call(format!("couldn't load a program: {error}")))?;
    let ep_report = &report.entrypoints[0];

    let total = ep_report.typed.total() + ep_report.malformed.total() + ep_report.examples.total();
    let accepted =
        ep_report.typed.accepted + ep_report.malformed.accepted + ep_report.examples.accepted;
    let inconclusive = ep_report.typed.inconclusive
        + ep_report.malformed.inconclusive
        + ep_report.examples.inconclusive;
    let compared_equal = ep_report.typed.compared_equal
        + ep_report.malformed.compared_equal
        + ep_report.examples.compared_equal;
    let allowed_difference = ep_report.typed.allowed_difference
        + ep_report.malformed.allowed_difference
        + ep_report.examples.allowed_difference;
    let different =
        ep_report.typed.different + ep_report.malformed.different + ep_report.examples.different;

    let reference_file = &args.reference;

    // Check whether any allowed difference has the reference refusing and the other accepting.
    // This is the case the module doc calls a difference: "what it refuses, the other must
    // refuse." On malformed solutions the optimizer trusts declared types, so a wrong-shape
    // failure on one side is excused — but the other side accepting what the reference refuses
    // still means the builds disagree about which solutions are valid.
    let reference_refused_other_accepted = ep_report.allowed.iter().any(|diff| {
        matches!(
            diff.reference,
            RunOutcome::Failed | RunOutcome::WrongShape | RunOutcome::MissingValue
        ) && matches!(
            diff.other,
            RunOutcome::Output(_) | RunOutcome::OutputTooLarge
        )
    });

    // Always print the allowed_difference count, including 0 when --malformed is given, so
    // that cases where the other side accepts what the reference refuses are visible.
    if allowed_difference > 0 || args.malformed {
        println!(
            "allowed_difference: {allowed_difference} run(s) where one side accepted what the other refused (allowed for malformed solutions)"
        );
        for diff in ep_report.allowed.iter().take(3) {
            print_difference(
                "allowed difference",
                diff,
                &witness_info,
                reference_file,
                args.export.as_deref(),
                hard_fork_2,
            );
        }
    }

    if ep_report.has_unexplained_difference() {
        println!("different: {different} difference(s) found ({total} runs, {accepted} accepted)");
        if inconclusive > 0 || ep_report.out_of_cost {
            println!(
                "  ({inconclusive} inconclusive, out_of_cost={})",
                ep_report.out_of_cost
            );
        }
        for diff in ep_report.differences.iter().take(3) {
            let kind = match diff.kind {
                rue_equiv::SolutionKind::Typed => "typed",
                rue_equiv::SolutionKind::Malformed => "malformed",
                rue_equiv::SolutionKind::Mutation => "mutation",
            };
            print_difference(
                &format!("difference ({kind})"),
                diff,
                &witness_info,
                reference_file,
                args.export.as_deref(),
                hard_fork_2,
            );
        }
        process::exit(1);
    }

    // R5: the reference refused and the other accepted — the builds disagree about which
    // solutions are valid, even if the mismatch is on a malformed solution.
    if reference_refused_other_accepted {
        println!(
            "different: the other side accepted {} run(s) that the reference refused",
            ep_report
                .allowed
                .iter()
                .filter(|diff| {
                    matches!(
                        diff.reference,
                        RunOutcome::Failed | RunOutcome::WrongShape | RunOutcome::MissingValue
                    ) && matches!(
                        diff.other,
                        RunOutcome::Output(_) | RunOutcome::OutputTooLarge
                    )
                })
                .count()
        );
        process::exit(1);
    }

    // Exit 3 unless at least one run had both outputs compared and equal. "Same" includes runs
    // where both sides failed, where no output was compared, and OutputTooLarge counts as
    // accepted without the outputs being compared.
    if compared_equal == 0 {
        println!(
            "not checked: no run compared two outputs and found them equal ({total} runs, {accepted} accepted, {inconclusive} inconclusive, out_of_cost={})",
            ep_report.out_of_cost
        );
        process::exit(3);
    }

    // R4: exit 3 when inconclusive runs outnumber equal ones. One equal run among many
    // inconclusive ones is not enough evidence that the builds agree.
    if inconclusive > compared_equal {
        println!(
            "not checked: inconclusive runs outnumber equal ones ({total} runs, {accepted} accepted, {compared_equal} compared equal, {inconclusive} inconclusive, out_of_cost={})",
            ep_report.out_of_cost
        );
        process::exit(3);
    }

    if inconclusive > 0 || ep_report.out_of_cost {
        println!(
            "same: no difference found ({total} runs, {accepted} accepted, {compared_equal} compared equal, {inconclusive} inconclusive, out_of_cost={})",
            ep_report.out_of_cost
        );
    } else {
        println!(
            "same: no difference found ({total} runs, {accepted} accepted, {compared_equal} compared equal)"
        );
    }
    // Repeat the function-type caveat on stdout so it's visible in the result, not just on
    // stderr.
    if !fn_caveat.is_empty() {
        println!("{fn_caveat}");
    }
    process::exit(0);
}
