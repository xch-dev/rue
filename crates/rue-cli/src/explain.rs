//! `rue explain`, which shows a compiled program as source-annotated pseudocode (see
//! `rue_explain`).

use std::{
    env, fs,
    path::{Path, PathBuf},
};

use anyhow::{Context, Result};
use clap::Parser;
use clvmr::{Allocator, serde::node_to_bytes};
use rue_clvm::assemble_for;
use rue_explain::Explanation;
use rue_options::find_project;

use crate::debug_metadata_path;

#[derive(Debug, Parser)]
pub struct ExplainArgs {
    /// The program, as CLVM or hex (with `--hex`), or a file that contains it (such as one from
    /// `rue build --all`, which is read as hex if its name ends in `.hex`)
    program: String,
    /// Read the program as hex, even if it isn't a `.hex` file
    #[clap(short = 'x', long)]
    hex: bool,
    /// The debug metadata sidecar of the program. For a program file, it defaults to the sidecar
    /// next to it (`foo.rue.hex` has `foo.rue.debug.clvm.bin`), if there is one. Without one,
    /// nothing is named
    #[clap(long, value_name = "PATH")]
    debug_metadata: Option<PathBuf>,
    /// Read the program with the operators of mainnet after hard fork 2, where opcodes 64 and 65
    /// are `secp256k1_verify` and `secp256r1_verify`. This is on if `hard_fork_2 = true` in the
    /// `Rue.toml` of the project that the program file is in, or for a program that isn't a file,
    /// that it's run inside of (found from the directory or its parents)
    #[clap(long)]
    hard_fork_2: bool,
}

pub fn explain(args: &ExplainArgs) -> Result<String> {
    explain_in(args, &env::current_dir()?)
}

/// Explains the program like [`explain`], with the operators of hard fork 2 if that's asked for,
/// or the project that the program file is in (or for a program that isn't a file, the directory
/// is in) is compiled for it.
pub fn explain_in(args: &ExplainArgs, dir: &Path) -> Result<String> {
    let file = dir.join(&args.program);
    let is_file = file.is_file();

    let project_dir = match file.parent() {
        Some(parent) if is_file => parent,
        _ => dir,
    };
    let hard_fork_2 = args.hard_fork_2
        || find_project(project_dir, true)?.is_some_and(|project| project.options.hard_fork_2);

    let (text, hex, sidecar_path) = if is_file {
        let text =
            fs::read_to_string(&file).with_context(|| format!("Couldn't read {}", args.program))?;
        let default_sidecar = debug_metadata_path(&file.to_string_lossy());
        let sidecar = args.debug_metadata.clone().or_else(|| {
            let default_sidecar = PathBuf::from(default_sidecar);
            default_sidecar.is_file().then_some(default_sidecar)
        });
        (
            text.trim().to_string(),
            args.hex || args.program.ends_with(".hex"),
            sidecar,
        )
    } else {
        (args.program.clone(), args.hex, args.debug_metadata.clone())
    };

    let program = if hex {
        hex::decode(&text).context("The program isn't valid hex")?
    } else {
        let mut allocator = Allocator::new();
        let ptr = assemble_for(&mut allocator, &text, hard_fork_2)?;
        node_to_bytes(&allocator, ptr)?
    };

    let sidecar = sidecar_path
        .map(|path| fs::read(&path).with_context(|| format!("Couldn't read {}", path.display())))
        .transpose()?;

    let explanation = Explanation::new_for(&program, sidecar.as_deref(), hard_fork_2)?;
    Ok(explanation.render().trim_end().to_string())
}
