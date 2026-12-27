//! `rue-lsp` says which version it is, rather than waiting for an editor.

use std::process::{Command, Stdio};

fn run(args: &[&str]) -> String {
    let output = Command::new(env!("CARGO_BIN_EXE_rue-lsp"))
        .args(args)
        .stdin(Stdio::null())
        .output()
        .unwrap();
    assert!(output.status.success());
    String::from_utf8(output.stdout).unwrap()
}

#[test]
fn version_and_help() {
    let version = format!("rue-lsp {}\n", env!("CARGO_PKG_VERSION"));
    assert_eq!(run(&["--version"]), version);
    assert_eq!(run(&["-V"]), version);
    assert_eq!(run(&["--stdio", "--version"]), version);

    let help = run(&["--help"]);
    assert!(help.contains("--version"), "{help}");
    assert_eq!(run(&["-h"]), help);
}

#[test]
fn other_arguments_are_ignored() {
    // It starts, and stops once its input ends without having printed anything
    assert_eq!(run(&["--stdio"]), "");
    assert_eq!(run(&["--clientProcessId=1"]), "");
}
