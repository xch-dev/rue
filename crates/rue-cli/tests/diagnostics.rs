//! `rue build --format json` and `rue test --format json` print one JSON object per diagnostic,
//! and the CLI exits with distinct codes, so an agent can tell "false" from "ran out of budget":
//! 0 accepted, 1 refused, 2 wrong call, 3 a budget ran out.

use std::{
    fs,
    path::Path,
    process::{Command, Output},
};

const RUE: &str = env!("CARGO_BIN_EXE_rue");

/// A project with a lint warning (the unused function) and an error with a suggestion (the spread
/// of a list builtin).
const MIXED_SOURCE: &str =
    "fn unused() -> Int {\n    1\n}\n\nfn main() -> Int {\n    sum(...[1, 2])\n}\n";

const OK_SOURCE: &str =
    "fn main() -> Int {\n    1\n}\n\ntest fn passes() {\n    assert main() == 1;\n}\n";

const ERROR_SOURCE: &str = "fn main() -> Int {\n    undefined_name\n}\n";

const FAILING_TEST_SOURCE: &str =
    "fn main() -> Int {\n    1\n}\n\ntest fn fails() {\n    assert main() == 2;\n}\n";

fn run(dir: &Path, args: &[&str]) -> Output {
    Command::new(RUE)
        .args(args)
        .current_dir(dir)
        .output()
        .unwrap()
}

fn code(output: &Output) -> i32 {
    output.status.code().unwrap()
}

fn stderr(output: &Output) -> String {
    String::from_utf8_lossy(&output.stderr).to_string()
}

fn write_project(dir: &Path, source: &str) {
    fs::create_dir_all(dir.join("src")).unwrap();
    fs::write(dir.join("Rue.toml"), "[compiler]\nentrypoint = \"src\"\n").unwrap();
    fs::write(dir.join("src/main.rue"), source).unwrap();
}

/// Each line of stderr parses as one JSON diagnostic.
fn json_lines(output: &Output) -> Vec<serde_json::Value> {
    stderr(output)
        .lines()
        .map(|line| serde_json::from_str(line).unwrap_or_else(|error| panic!("{error}: {line}")))
        .collect()
}

#[test]
fn json_format_pins_the_diagnostic_shape() {
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), MIXED_SOURCE);

    let output = run(dir.path(), &["build", "--format", "json"]);
    assert_eq!(code(&output), 1, "stderr: {}", stderr(&output));

    let diagnostics = json_lines(&output);
    assert_eq!(diagnostics.len(), 2, "stderr: {}", stderr(&output));

    // The shape every diagnostic has: a stable `code`, the `severity`, the `file`, a 1-based
    // `range` of `[line, column]` pairs, the `message`, and optional `notes` and `suggestions`
    // whose `edits` a tool can apply. (Compared as values, so the key order in the text doesn't
    // matter.)
    let expected: Vec<serde_json::Value> = serde_json::from_str(
        r#"[
          {
            "code": "unused_function",
            "severity": "warning",
            "file": "main.rue",
            "range": { "start": [1, 4], "end": [1, 10] },
            "message": "Unused function `unused`"
          },
          {
            "code": "E0101",
            "severity": "error",
            "file": "main.rue",
            "range": { "start": [6, 9], "end": [6, 12] },
            "message": "`sum` takes the list itself, so its arguments can't be spread",
            "suggestions": [
              {
                "message": "Remove the `...`",
                "applicability": "machine_applicable",
                "edits": [
                  { "range": { "start": [6, 9], "end": [6, 12] }, "text": "" }
                ]
              }
            ]
          }
        ]"#,
    )
    .unwrap();
    assert_eq!(diagnostics, expected);

    // The human format is unchanged: no JSON, and the error still fails the build
    let output = run(dir.path(), &["build"]);
    assert_eq!(code(&output), 1);
    assert!(
        stderr(&output).contains("Error: `sum` takes the list itself"),
        "stderr: {}",
        stderr(&output)
    );
    assert!(
        stderr(&output).contains("Warning[unused_function]"),
        "stderr: {}",
        stderr(&output)
    );

    // `rue test --format json` prints diagnostics the same way
    let output = run(dir.path(), &["test", "--format", "json"]);
    assert_eq!(code(&output), 1);
    let diagnostics = json_lines(&output);
    assert!(diagnostics.iter().all(|d| d["code"].is_string()));
}

#[test]
fn exit_codes_distinguish_accepted_refused_wrong_call_and_budget() {
    // Accepted
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), OK_SOURCE);
    assert_eq!(code(&run(dir.path(), &["build"])), 0);
    assert_eq!(code(&run(dir.path(), &["test"])), 0);

    // Refused: compile errors, and a failing test
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), ERROR_SOURCE);
    assert_eq!(code(&run(dir.path(), &["build"])), 1);

    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), FAILING_TEST_SOURCE);
    assert_eq!(code(&run(dir.path(), &["test"])), 1);

    // Wrong call: no project, a project pinned to another version, a bad flag, an unknown export,
    // and an invalid program for `rue debug`
    let dir = tempfile::tempdir().unwrap();
    assert_eq!(code(&run(dir.path(), &["build"])), 2);

    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), OK_SOURCE);
    fs::write(
        dir.path().join("Rue.toml"),
        "[compiler]\nversion = \"0.0.0\"\nentrypoint = \"src\"\n",
    )
    .unwrap();
    assert_eq!(code(&run(dir.path(), &["build"])), 2);

    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), OK_SOURCE);
    assert_eq!(code(&run(dir.path(), &["build", "--no-such-flag"])), 2);
    assert_eq!(code(&run(dir.path(), &["build", "--export", "nope"])), 2);
    assert_eq!(code(&run(dir.path(), &["debug", "not a program"])), 2);

    // Budget ran out: a test or a program that exceeds `--max-cost`
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), OK_SOURCE);
    assert_eq!(code(&run(dir.path(), &["test", "--max-cost", "1"])), 3);
    assert_eq!(
        code(&run(dir.path(), &["debug", "(q . 1)", "--max-cost", "1"])),
        3
    );
    assert_eq!(code(&run(dir.path(), &["debug", "(q . 1)"])), 0);
}
