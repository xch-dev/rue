//! `rue-lsp` says which version it is, rather than waiting for an editor.

use std::io::Write;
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
    let mut child = Command::new(env!("CARGO_BIN_EXE_rue-lsp"))
        .args(["--stdio", "--clientProcessId=1"])
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()
        .unwrap();
    let request = r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}"#;
    write!(
        child.stdin.take().unwrap(),
        "Content-Length: {}\r\n\r\n{request}",
        request.len()
    )
    .unwrap();
    let output = child.wait_with_output().unwrap();
    assert!(output.status.success());
    let response = String::from_utf8(output.stdout).unwrap();
    let (_, body) = response.split_once("\r\n\r\n").unwrap();
    let response: serde_json::Value = serde_json::from_str(body).unwrap();
    assert_eq!(
        response["result"]["serverInfo"]["version"],
        env!("CARGO_PKG_VERSION")
    );
}
