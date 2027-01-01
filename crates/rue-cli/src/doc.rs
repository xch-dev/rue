use std::fmt::Write;

use anyhow::{Result, bail};
use clap::Parser;
use rue_lsp::std_docs;

#[derive(Debug, Parser)]
pub struct DocArgs {
    /// The name of a function, type, constant or module, such as `sha256` or `CreateCoin`,
    /// without the path of the module that it's in
    name: String,
}

/// Describes what the standard library has with the name: where it's declared, its declaration and
/// its documentation.
pub fn doc(args: &DocArgs) -> Result<String> {
    let docs = std_docs(&args.name)?;

    if docs.is_empty() {
        bail!(
            "Nothing in the standard library is named `{}` (`rue doc std` lists its modules)",
            args.name
        );
    }

    let mut output = String::new();

    for (i, doc) in docs.iter().enumerate() {
        if i > 0 {
            output.push('\n');
        }

        if let Some(file) = &doc.file {
            writeln!(output, "// {file}")?;
        }

        writeln!(output, "{}", doc.declaration)?;

        if let Some(documentation) = &doc.documentation {
            writeln!(output, "\n{documentation}")?;
        }
    }

    Ok(output)
}
