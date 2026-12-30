//! `rue equiv`: checks whether two programs behave the same on generated solutions.
//!
//! Exit codes: 0 no difference, 1 a difference, 2 wrong call, 3 nothing checked.

use std::{path::Path, process};

use anyhow::Result;
use clap::Parser;
use rue_attack::Target;
use rue_equiv::{CompareConfig, Entrypoint, compare};

#[derive(Debug, Parser)]
pub struct EquivArgs {
    /// The reference program: a .rue file or a hex file
    reference: String,
    /// The program to compare against: a .rue file or a hex file
    other: String,
    /// How many solutions to run
    #[clap(long, default_value_t = 2000)]
    runs: u64,
    /// What the random choices are made from
    #[clap(long, default_value_t = 0)]
    seed: u64,
    /// Also run malformed solutions
    #[clap(long)]
    malformed: bool,
}

pub fn equiv(args: &EquivArgs) -> Result<()> {
    let ref_path = Path::new(&args.reference);
    let other_path = Path::new(&args.other);

    // Read both programs as hex (simplified: both sides must be hex for now)
    let ref_hex = std::fs::read_to_string(ref_path)?;
    let other_hex = std::fs::read_to_string(other_path)?;
    let ref_program = hex::decode(ref_hex.trim())?;
    let other_program = hex::decode(other_hex.trim())?;

    // Equal programs are identical
    if ref_program == other_program {
        println!("identical");
        process::exit(0);
    }

    // Both sides are hex: use untyped target
    eprintln!("note: both sides are hex, no type information available");
    let target = Target::untyped(ref_program.clone(), clvmr::ClvmFlags::empty());

    let config = CompareConfig {
        seed: args.seed,
        typed_runs: args.runs,
        malformed_runs: if args.malformed { args.runs } else { 0 },
        ..CompareConfig::default()
    };

    let entrypoint = Entrypoint {
        name: "main".to_string(),
        reference_program: ref_program,
        other_program,
        target,
        examples: Vec::new(),
    };

    let report = compare(&config, &[entrypoint])?;
    let ep_report = &report.entrypoints[0];

    let total = ep_report.typed.total() + ep_report.malformed.total();
    let accepted = ep_report.typed.accepted + ep_report.malformed.accepted;

    if ep_report.has_unexplained_difference() {
        println!(
            "different: {} difference(s) found ({} runs, {} accepted)",
            ep_report.typed.different + ep_report.malformed.different,
            total,
            accepted
        );
        for diff in ep_report.differences.iter().take(3) {
            println!("  solution: {:?}", diff.solution);
            println!("  reference: {:?}", diff.reference);
            println!("  other: {:?}", diff.other);
        }
        process::exit(1);
    }

    if accepted == 0 {
        println!("not checked: the reference accepted no solution ({} runs)", total);
        process::exit(3);
    }

    println!("same: no difference found ({} runs, {} accepted)", total, accepted);
    process::exit(0);
}
