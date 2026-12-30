//! `rue equiv`: checks whether two programs behave the same on generated solutions.
//!
//! Each side is a `.rue` source file or a hex file. At least one side must be source, so that
//! the parameter types are known. The first side is the reference: what it accepts, the other
//! must accept with the same output; what it refuses, the other must refuse.
//!
//! Exit codes: 0 no difference found, 1 a difference with its witness, 2 wrong call, 3 nothing
//! checked (the reference accepted no solution).

use std::{path::Path, process};

use anyhow::Result;
use clap::Parser;
use clvmr::{Allocator, serde::node_to_bytes};
use rue_attack::Target;
use rue_compiler::{Compiler, FileTree, normalize_path};
use rue_diagnostic::SourceKind;
use rue_equiv::{CompareConfig, Entrypoint, compare};
use rue_options::CompilerOptions;

use crate::wrong_call;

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
    #[clap(long, default_value_t = 2000)]
    runs: u64,
    /// What the random choices are made from
    #[clap(long, default_value_t = 0)]
    seed: u64,
    /// Also run malformed solutions (solutions that don't match the declared types)
    #[clap(long)]
    malformed: bool,
    /// The maximum cost of one run
    #[clap(long, default_value_t = 50_000_000)]
    max_cost: u64,
    /// The maximum total cost of all runs
    #[clap(long, default_value_t = 10_000_000_000)]
    max_total_cost: u64,
    /// Target mainnet as it will be after hard fork 2
    #[clap(long)]
    hard_fork_2: bool,
    /// Target CLVM with the `LIMITS` flag
    #[clap(long)]
    operand_limits: bool,
}

/// A loaded side: the serialized program, and for source sides the compiler context, file tree
/// and source kind needed to build a `Target`.
struct Side {
    program: Vec<u8>,
    source: Option<SourceSide>,
}

struct SourceSide {
    ctx: Compiler,
    tree: FileTree,
    kind: SourceKind,
}

/// Loads one side: a .rue source file (compiled) or a hex file (read as bytes).
fn load_side(path: &str, export: Option<&str>, hard_fork_2: bool, operand_limits: bool) -> Result<Side> {
    let p = Path::new(path);

    if p.extension().is_some_and(|ext| ext == "rue") {
        // Source file: compile it
        if !p.exists() {
            return Err(wrong_call(format!("File `{path}` not found")));
        }
        let kind = normalize_path(p)?;
        let base_path = p
            .parent()
            .unwrap_or(Path::new("."))
            .canonicalize()
            .unwrap_or_else(|_| p.parent().unwrap().to_path_buf());

        let options = CompilerOptions {
            hard_fork_2,
            operand_limits,
            ..CompilerOptions::default()
        };
        let mut ctx = Compiler::new(options);
        let tree = FileTree::compile_file(&mut ctx, p)?;
        let mut allocator = Allocator::new();

        let program = if let Some(export_name) = export {
            let exports = tree.exports(
                &mut ctx,
                &mut allocator,
                Some(&kind),
                Some(export_name),
                &base_path,
            )?;
            let Some(export) = exports.into_iter().next() else {
                return Err(wrong_call(format!("Export `{export_name}` not found in `{path}`")));
            };
            node_to_bytes(&allocator, export.ptr)?
        } else {
            let Some(program) = tree.main(&mut ctx, &mut allocator, &kind, base_path.clone())?
            else {
                return Err(wrong_call(format!("No `main` function found in `{path}`")));
            };
            node_to_bytes(&allocator, program)?
        };

        Ok(Side {
            program,
            source: Some(SourceSide { ctx, tree, kind }),
        })
    } else {
        // Hex file
        let text = std::fs::read_to_string(p)
            .map_err(|e| wrong_call(format!("Cannot read `{path}`: {e}")))?;
        let trimmed = text.trim();
        let hex_str = trimmed.strip_prefix("0x").unwrap_or(trimmed);
        let program = hex::decode(hex_str)
            .map_err(|e| wrong_call(format!("Invalid hex in `{path}`: {e}")))?;
        Ok(Side {
            program,
            source: None,
        })
    }
}

/// Builds a `Target` from a source side, looking up the entrypoint symbol.
fn target_from_source(
    side: &mut SourceSide,
    export: Option<&str>,
    program: &[u8],
) -> Result<Target> {
    let scope = side
        .tree
        .find(&side.kind)
        .map(|file| side.ctx.module(file.module).scope)
        .ok_or_else(|| wrong_call("Source file not found in the file tree"))?;

    let symbol = if let Some(export_name) = export {
        side.ctx.scope(scope).symbol(export_name)
    } else {
        side.ctx.scope(scope).symbol("main")
    };

    let Some(symbol) = symbol else {
        let name = export.unwrap_or("main");
        return Err(wrong_call(format!("`{name}` not found")));
    };

    let Some(function) = rue_attack::entrypoint_function(&side.ctx, symbol) else {
        let name = export.unwrap_or("main");
        return Err(wrong_call(format!("`{name}` isn't a function")));
    };

    let flags = side.ctx.target().flags();
    Target::new(&mut side.ctx, function, program.to_vec(), flags)
        .ok_or_else(|| wrong_call("Entrypoint isn't a function"))
}

pub fn equiv(args: &EquivArgs) -> Result<()> {
    let mut ref_side = load_side(&args.reference, args.export.as_deref(), args.hard_fork_2, args.operand_limits)?;
    let mut other_side = load_side(&args.other, args.export.as_deref(), args.hard_fork_2, args.operand_limits)?;

    // Equal programs are identical: no search needed
    if ref_side.program == other_side.program {
        println!("identical");
        process::exit(0);
    }

    // At least one side must be source, so that parameter types are known
    let target = if let Some(ref mut source) = ref_side.source {
        target_from_source(source, args.export.as_deref(), &ref_side.program)?
    } else if let Some(ref mut source) = other_side.source {
        target_from_source(source, args.export.as_deref(), &ref_side.program)?
    } else {
        return Err(wrong_call(
            "Both sides are hex files. At least one side must be a .rue source file so that \
             the parameter types are known.",
        ));
    };

    let config = CompareConfig {
        seed: args.seed,
        typed_runs: args.runs,
        malformed_runs: if args.malformed { args.runs } else { 0 },
        max_cost: args.max_cost,
        max_total_cost: args.max_total_cost,
        max_differences: 16,
    };

    let entrypoint = Entrypoint {
        name: args.export.clone().unwrap_or_else(|| "main".to_string()),
        reference_program: ref_side.program,
        other_program: other_side.program,
        target,
        examples: Vec::new(),
    };

    let report = compare(&config, &[entrypoint])?;
    let ep_report = &report.entrypoints[0];

    let total = ep_report.typed.total()
        + ep_report.malformed.total()
        + ep_report.examples.total();
    let accepted =
        ep_report.typed.accepted + ep_report.malformed.accepted + ep_report.examples.accepted;
    let inconclusive =
        ep_report.typed.inconclusive + ep_report.malformed.inconclusive + ep_report.examples.inconclusive;

    if ep_report.has_unexplained_difference() {
        let different = ep_report.typed.different
            + ep_report.malformed.different
            + ep_report.examples.different;
        println!(
            "different: {different} difference(s) found ({total} runs, {accepted} accepted)"
        );
        if inconclusive > 0 || ep_report.out_of_cost {
            println!("  ({inconclusive} inconclusive, out_of_cost={})", ep_report.out_of_cost);
        }
        for diff in ep_report.differences.iter().take(3) {
            println!("  solution: {:?}", diff.solution);
            println!("  reference: {:?}", diff.reference);
            println!("  other: {:?}", diff.other);
        }
        process::exit(1);
    }

    if accepted == 0 {
        println!("not checked: the reference accepted no solution ({total} runs, {inconclusive} inconclusive)");
        process::exit(3);
    }

    if inconclusive > 0 || ep_report.out_of_cost {
        println!(
            "same: no difference found ({total} runs, {accepted} accepted, {inconclusive} inconclusive, out_of_cost={})",
            ep_report.out_of_cost
        );
    } else {
        println!("same: no difference found ({total} runs, {accepted} accepted)");
    }
    process::exit(0);
}
