//! `rue explain`, which shows a compiled program as source-annotated pseudocode (see
//! `rue_explain`).

use std::{
    env, fs,
    path::{Path, PathBuf},
};

use anyhow::{Context, Result, bail};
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

    // A path that isn't a file would be read as an atom, so a mistyped path is an error rather
    // than the explanation of something else. CLVM text that's a list can't be a path.
    let looks_like_path = !args.program.trim_start().starts_with('(')
        && (args.program.contains(['/', '\\'])
            || [".hex", ".clvm"]
                .iter()
                .any(|extension| args.program.ends_with(extension)));
    if file.is_dir() || (!is_file && looks_like_path) {
        bail!("{} isn't a program file", args.program);
    }

    // Where the file really is, rather than through any `..` or symlink in its path
    let canonical = is_file.then(|| fs::canonicalize(&file)).transpose()?;

    let project_dir = canonical.as_deref().and_then(Path::parent).unwrap_or(dir);
    let hard_fork_2 = args.hard_fork_2
        || find_project(project_dir, true)?.is_some_and(|project| project.options.hard_fork_2);

    let (text, hex, sidecar_path) = if is_file {
        let text =
            fs::read_to_string(&file).with_context(|| format!("Couldn't read {}", args.program))?;
        // The sidecar next to the file, or to the file that it's a link to
        let sidecar = args.debug_metadata.clone().or_else(|| {
            [Some(&file), canonical.as_ref()]
                .into_iter()
                .flatten()
                .map(|path| PathBuf::from(debug_metadata_path(&path.to_string_lossy())))
                .find(|sidecar| sidecar.is_file())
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
