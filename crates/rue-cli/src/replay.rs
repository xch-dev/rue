//! The commands that replay a run, which `rue attack` and `rue equiv` print with a solution.

use clvmr::{Allocator, serde::node_to_bytes};
use rue_attack::Value;
use rue_clvm::{assemble_for, disassemble_value};
use rue_lir::ClvmTarget;

use crate::TargetArgs;

/// The value as CLVM text, which doesn't recurse along lists the way `Debug` does.
pub fn text(value: &Value) -> String {
    let mut allocator = Allocator::new();
    match value.to_node(&mut allocator) {
        Ok(node) => disassemble_value(&allocator, node),
        Err(error) => format!("<{error}>"),
    }
}

/// The value as serialized hex.
pub fn hex_of(value: &Value) -> String {
    let mut allocator = Allocator::new();
    value
        .to_node(&mut allocator)
        .ok()
        .and_then(|node| node_to_bytes(&allocator, node).ok())
        .map(hex::encode)
        .unwrap_or_default()
}

/// A word of a shell command, quoted if it has to be.
fn shell_word(word: &str) -> String {
    if !word.is_empty()
        && word
            .chars()
            .all(|c| c.is_ascii_alphanumeric() || "-_./=".contains(c))
    {
        word.to_string()
    } else {
        format!("'{}'", word.replace('\'', "'\\''"))
    }
}

/// A file as a word of a shell command, which doesn't look like a flag: `-x.rue` is given as
/// `./-x.rue`.
fn shell_file(file: &str) -> String {
    if file.starts_with('-') {
        shell_word(&format!("./{file}"))
    } else {
        shell_word(file)
    }
}

/// The flags of `rue build` and `rue debug` that target the same CLVM as the run did, wherever
/// they're run. What isn't the default is always passed, since it may come from a `Rue.toml` that
/// `rue debug` doesn't find, and so is a flag that may override one.
fn target_flags(args: TargetArgs, target: ClvmTarget) -> &'static str {
    if target.hard_fork_2 {
        " --hard-fork-2"
    } else if !target.operand_limits {
        " --no-operand-limits"
    } else if args.operand_limits {
        " --operand-limits"
    } else {
        ""
    }
}

/// Where the program that's replayed comes from.
#[derive(Debug, Clone)]
pub enum ReplayProgram {
    /// An entrypoint of a source file: `main`, or an export.
    Source {
        file: String,
        export: Option<String>,
    },
    /// A hex file. It's `plain` if it's only the hex, without line breaks in it or a prefix.
    Hex { file: String, plain: bool },
}

/// The command that runs the program with the arguments. They're given as text where reading the
/// text gives the same arguments back, and as hex otherwise: an atom such as `0x0001` is written
/// as it is, but one that's written as a string may not be, and a solution that is one negative
/// number would be read as a flag. The arguments of a hex file are always hex.
pub fn replay(
    program: &ReplayProgram,
    args: TargetArgs,
    target: ClvmTarget,
    arguments: &Value,
) -> String {
    let flags = target_flags(args, target);

    let (file, export) = match program {
        ReplayProgram::Source { file, export } => (shell_file(file), export),
        ReplayProgram::Hex { file, plain } => {
            let file = shell_file(file);
            let read = if *plain {
                format!("cat {file}")
            } else {
                format!("tr -d '[:space:]' < {file} | sed 's/^0x//'")
            };
            return format!("rue debug -x{flags} \"$({read})\" {}", hex_of(arguments));
        }
    };
    let export = export.as_ref().map_or_else(String::new, |export| {
        format!(" --export {}", shell_word(export))
    });

    let as_text = text(arguments);
    let mut allocator = Allocator::new();
    let same = !as_text.contains('\'')
        && !as_text.starts_with('-')
        && assemble_for(&mut allocator, &as_text, target.hard_fork_2)
            .ok()
            .and_then(|node| Value::from_node(&allocator, node))
            .is_some_and(|read| read == *arguments);

    if same {
        format!("rue debug{flags} \"$(rue build {file}{export}{flags})\" '{as_text}'")
    } else {
        format!(
            "rue debug -x{flags} \"$(rue build -x {file}{export}{flags})\" {}",
            hex_of(arguments)
        )
    }
}
