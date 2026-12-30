//! `rue equiv`: checks whether two programs behave the same on generated solutions.
//!
//! Each side is a `.rue` source file or a hex file. At least one side must be source, so that
//! the parameter types are known. The first side is the reference: what it accepts, the other
//! must accept with the same output; what it refuses, the other must refuse.
//!
//! Exit codes: 0 no difference found, 1 a difference with its witness, 2 wrong call, 3 nothing
//! checked (no run compared two outputs and found them equal).

use std::{path::Path, process};

use anyhow::Result;
use clap::{Parser, value_parser};
use clvmr::{Allocator, ClvmFlags, serde::node_to_bytes};
use rue_attack::{Shape, Target};
use rue_compiler::normalize_path;
use rue_equiv::{CompareConfig, Difference, Entrypoint, compare};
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
    /// A hex file, read as bytes.
    Hex { program: Vec<u8> },
}

impl Side {
    fn program(&self) -> &[u8] {
        match self {
            Side::Source { program, .. } => program,
            Side::Hex { program } => program,
        }
    }
}

/// Loads a `.rue` source file through `load_project`, which handles `Rue.toml`, imports,
/// version pins and diagnostics, and compiles the entrypoint (`main` or `--export`).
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

/// Loads a hex file as the serialized program.
fn load_hex_side(path: &str) -> Result<Side> {
    let text = std::fs::read_to_string(path)
        .map_err(|e| wrong_call(format!("Cannot read `{path}`: {e}")))?;
    let trimmed = text.trim();
    let hex_str = trimmed.strip_prefix("0x").unwrap_or(trimmed);
    let program =
        hex::decode(hex_str).map_err(|e| wrong_call(format!("Invalid hex in `{path}`: {e}")))?;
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

/// Prints a note for each parameter whose type is a function: a generated function value
/// returns a value of its result type and ignores its arguments, so a difference that only
/// shows when the function is called with particular arguments isn't found.
fn note_function_parameters(target: &Target) {
    for parameter in &target.parameters {
        if matches!(target.shapes.get(parameter.shape), Shape::Function(_)) {
            eprintln!(
                "note: parameter `{}` has a function type: generated function values ignore their arguments, so differences that only show when the function is called may not be found",
                parameter.name
            );
        }
    }
}

/// Prints one difference witness, with its curried values.
fn print_difference(label: &str, diff: &Difference) {
    println!("  {label}");
    for (i, value) in diff.curried.iter().enumerate() {
        println!("    curried[{i}] = {value:?}");
    }
    println!("    solution: {:?}", diff.solution);
    println!("    reference: {:?}", diff.reference);
    println!("    other: {:?}", diff.other);
}

pub fn equiv(args: &EquivArgs) -> Result<()> {
    let ref_side = load_side(args, &args.reference)?;
    let other_side = load_side(args, &args.other)?;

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

    note_function_parameters(&target);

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

    let report = compare(&config, &[entrypoint])?;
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

    // C4: always print the allowed_difference count with a witness, so that cases where the
    // other side accepts what the reference refuses are visible even without `--malformed`.
    if allowed_difference > 0 {
        println!(
            "allowed_difference: {allowed_difference} run(s) where one side accepted what the other refused (allowed for malformed solutions)"
        );
        for diff in ep_report.allowed.iter().take(3) {
            print_difference("allowed difference", diff);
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
            print_difference(&format!("difference ({kind})"), diff);
        }
        process::exit(1);
    }

    // C1: exit 3 unless at least one run had both outputs compared and equal. "Same" includes
    // runs where both sides failed, where no output was compared, and OutputTooLarge counts as
    // accepted without the outputs being compared.
    if compared_equal == 0 {
        println!(
            "not checked: no run compared two outputs and found them equal ({total} runs, {accepted} accepted, {inconclusive} inconclusive, out_of_cost={})",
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
    process::exit(0);
}
