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
use rue_compiler::clvm_target;
use rue_explain::Explanation;
use rue_options::{CompilerOptions, find_project};

use crate::{TargetArgs, debug_metadata_path};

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
    /// The program is read with the operators of the target, which is also set by the `Rue.toml`
    /// of the project it's run inside of (found from the current directory or its parents)
    #[clap(flatten)]
    target: TargetArgs,
}

pub fn explain(args: &ExplainArgs) -> Result<String> {
    explain_in(args, &env::current_dir()?)
}

/// Explains the program like [`explain`], with the operators of the target that's asked for, or
/// that the project the directory is in is compiled for.
pub fn explain_in(args: &ExplainArgs, dir: &Path) -> Result<String> {
    let mut options =
        find_project(dir, true)?.map_or_else(CompilerOptions::debug, |project| project.options);
    args.target.apply(&mut options)?;
    let hard_fork_2 = clvm_target(&options).hard_fork_2;

    let (text, hex, sidecar_path) = if Path::new(&args.program).is_file() {
        let text = fs::read_to_string(&args.program)
            .with_context(|| format!("Couldn't read {}", args.program))?;
        let default_sidecar = debug_metadata_path(&args.program);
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
