//! `rue check` compiles a project without generating code, and reports holes (`?`) with the type
//! expected where each one is and what's in scope there. Without `--allow-holes` a hole is an error
//! and every command refuses the program; with it, `rue check` only warns. `rue build` and
//! `rue test` never allow holes, so a hole can't reach a generated program.

use std::{
    fs,
    path::Path,
    process::{Command, Output},
};

const RUE: &str = env!("CARGO_BIN_EXE_rue");

const HOLE_SOURCE: &str = "fn add(a: Int, b: Int) -> Int {\n    a + b\n}\n\nfn main() -> Int {\n    let x = 5;\n    add(x, ?)\n}\n";

const OK_SOURCE: &str =
    "fn main() -> Int {\n    1\n}\n\ntest fn passes() {\n    assert main() == 1;\n}\n";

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

fn stdout(output: &Output) -> String {
    String::from_utf8_lossy(&output.stdout).to_string()
}

fn write_project(dir: &Path, source: &str) {
    fs::create_dir_all(dir.join("src")).unwrap();
    fs::write(dir.join("Rue.toml"), "[compiler]\nentrypoint = \"src\"\n").unwrap();
    fs::write(dir.join("src/main.rue"), source).unwrap();
}

/// Each line of stderr parses as one JSON object.
fn json_lines(output: &Output) -> Vec<serde_json::Value> {
    stderr(output)
        .lines()
        .map(|line| serde_json::from_str(line).unwrap_or_else(|error| panic!("{error}: {line}")))
        .collect()
}

#[test]
fn check_refuses_a_hole_without_allow_holes() {
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), HOLE_SOURCE);

    let output = run(dir.path(), &["check"]);
    assert_eq!(code(&output), 1, "stderr: {}", stderr(&output));
    let stderr = stderr(&output);
    assert!(
        stderr.contains("a hole `?`, expected a value of type `Int`"),
        "stderr: {stderr}"
    );
    assert!(
        stderr.contains("in scope: `x: 5`, `add: fn(a: Int, b: Int) -> Int`"),
        "stderr: {stderr}"
    );
}

#[test]
fn check_allow_holes_warns_with_the_expected_type_and_scope() {
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), HOLE_SOURCE);

    let output = run(dir.path(), &["check", "--allow-holes"]);
    assert_eq!(code(&output), 0, "stderr: {}", stderr(&output));
    let stderr = stderr(&output);
    assert!(stderr.contains("Warning"), "stderr: {stderr}");
    assert!(
        stderr.contains("a hole `?`, expected a value of type `Int` at main.rue:7:12"),
        "stderr: {stderr}"
    );
    assert!(
        stderr.contains("in scope: `x: 5`, `add: fn(a: Int, b: Int) -> Int`, `main: fn() -> Int`"),
        "stderr: {stderr}"
    );
}

#[test]
fn check_on_a_clean_project_is_accepted() {
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), OK_SOURCE);

    for args in [&["check"][..], &["check", "--allow-holes"][..]] {
        let output = run(dir.path(), args);
        assert_eq!(
            code(&output),
            0,
            "args: {args:?}, stderr: {}",
            stderr(&output)
        );
        assert_eq!(stderr(&output), "", "args: {args:?}");
    }
}

/// `rue build` never allows holes: it refuses, and prints no program.
#[test]
fn build_refuses_a_hole_and_prints_no_program() {
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), HOLE_SOURCE);

    let output = run(dir.path(), &["build"]);
    assert_eq!(code(&output), 1, "stderr: {}", stderr(&output));
    assert!(
        stderr(&output).contains("a hole `?`"),
        "stderr: {}",
        stderr(&output)
    );
    assert_eq!(stdout(&output), "", "a hole must not produce a program");
}

#[test]
fn test_refuses_a_hole() {
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), HOLE_SOURCE);

    let output = run(dir.path(), &["test"]);
    assert_eq!(code(&output), 1, "stderr: {}", stderr(&output));
    assert!(
        stderr(&output).contains("a hole `?`"),
        "stderr: {}",
        stderr(&output)
    );
}

/// In JSON, the hole is one diagnostic record with its stable code, the severity, and the
/// expected type and scope in the message and notes.
#[test]
fn json_records_pin_the_hole_diagnostic() {
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), HOLE_SOURCE);

    let output = run(dir.path(), &["check", "--allow-holes", "--format", "json"]);
    assert_eq!(code(&output), 0, "stderr: {}", stderr(&output));

    let diagnostics = json_lines(&output);
    assert_eq!(diagnostics.len(), 1, "stderr: {}", stderr(&output));

    let expected: serde_json::Value = serde_json::from_str(
        r#"{
          "type": "diagnostic",
          "code": "E0122",
          "severity": "warning",
          "file": "src/main.rue",
          "range": { "start": [7, 12], "end": [7, 13] },
          "message": "a hole `?`, expected a value of type `Int`",
          "notes": [{ "message": "in scope: `x: 5`, `add: fn(a: Int, b: Int) -> Int`, `main: fn() -> Int`" }]
        }"#,
    )
    .unwrap();
    assert_eq!(diagnostics[0], expected, "stderr: {}", stderr(&output));

    // Without `--allow-holes`, the same hole is an error and the run is refused
    let output = run(dir.path(), &["check", "--format", "json"]);
    assert_eq!(code(&output), 1, "stderr: {}", stderr(&output));
    let diagnostics = json_lines(&output);
    assert_eq!(diagnostics.len(), 1, "stderr: {}", stderr(&output));
    assert_eq!(diagnostics[0]["code"], "E0122");
    assert_eq!(diagnostics[0]["severity"], "error");
}

/// `rue build --format json` reports the hole as an error and writes no program record.
#[test]
fn build_json_reports_the_hole_as_an_error() {
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), HOLE_SOURCE);

    let output = run(dir.path(), &["build", "--format", "json"]);
    assert_eq!(code(&output), 1, "stderr: {}", stderr(&output));
    assert_eq!(stdout(&output), "");

    let diagnostics = json_lines(&output);
    assert_eq!(diagnostics.len(), 1, "stderr: {}", stderr(&output));
    assert_eq!(diagnostics[0]["code"], "E0122");
    assert_eq!(diagnostics[0]["severity"], "error");
}

/// `rue fmt` keeps a hole as it is.
#[test]
fn fmt_keeps_a_hole() {
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), HOLE_SOURCE);

    let output = run(dir.path(), &["fmt"]);
    assert_eq!(code(&output), 0, "stderr: {}", stderr(&output));
    let formatted = fs::read_to_string(dir.path().join("src/main.rue")).unwrap();
    assert!(formatted.contains("add(x, ?)"), "formatted: {formatted}");
}

/// A hole that leaves a generic of the call uninferred is still reported: its diagnostic names the
/// generic, which must not make it count as a follow-on of another error and get dropped, leaving
/// `rue check` silent with exit 0.
#[test]
fn a_hole_as_a_generic_call_argument_is_reported() {
    let dir = tempfile::tempdir().unwrap();
    write_project(
        dir.path(),
        "import std::list::length;\n\nfn main() -> Int {\n    length(?)\n}\n",
    );

    let output = run(dir.path(), &["check"]);
    assert_eq!(code(&output), 1, "stderr: {}", stderr(&output));
    assert!(
        stderr(&output).contains("a hole `?`, expected a value of type `List<T>`"),
        "the hole must be reported, not dropped: stderr: {}",
        stderr(&output)
    );

    let output = run(dir.path(), &["check", "--allow-holes", "--format", "json"]);
    assert_eq!(code(&output), 0, "stderr: {}", stderr(&output));
    let diagnostics = json_lines(&output);
    assert_eq!(diagnostics.len(), 1, "stderr: {}", stderr(&output));
    assert_eq!(diagnostics[0]["code"], "E0122");
    assert_eq!(diagnostics[0]["severity"], "warning");
}

/// An allowed hole in a const expression must not reach const evaluation, which would panic in a
/// debug build: `rue check --allow-holes` reports the hole and exits 0.
#[test]
fn an_allowed_hole_in_a_const_expression_does_not_panic() {
    let dir = tempfile::tempdir().unwrap();
    write_project(
        dir.path(),
        "const FEE: Int = ?;\nconst DOUBLE: Int = const { FEE * 2 };\nfn main() -> Int {\n    DOUBLE\n}\n",
    );

    let output = run(dir.path(), &["check", "--allow-holes"]);
    assert_eq!(code(&output), 0, "stderr: {}", stderr(&output));
    assert!(
        stderr(&output).contains("a hole `?`, expected a value of type `Int`"),
        "stderr: {}",
        stderr(&output)
    );
    assert!(
        !stderr(&output).contains("Const expression failed"),
        "stderr: {}",
        stderr(&output)
    );

    let output = run(dir.path(), &["check"]);
    assert_eq!(code(&output), 1, "stderr: {}", stderr(&output));
}

/// A wrong call (no project) is reported as a JSON `error` record on stderr with exit 2.
#[test]
fn check_json_reports_wrong_calls_as_json() {
    let dir = tempfile::tempdir().unwrap();

    let output = run(dir.path(), &["check", "--format", "json"]);
    assert_eq!(code(&output), 2, "stderr: {}", stderr(&output));
    let records = json_lines(&output);
    assert_eq!(records.len(), 1, "stderr: {}", stderr(&output));
    assert_eq!(records[0]["type"], "error");
}

/// The query commands compile with holes disallowed, so they refuse a holed program.
#[test]
fn query_commands_refuse_a_hole() {
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), HOLE_SOURCE);

    for args in [
        &["type", "src/main.rue", "main"][..],
        &["eval", "src/main.rue", "main"][..],
        &["info", "src/main.rue:7:12"][..],
    ] {
        let output = run(dir.path(), args);
        assert_eq!(
            code(&output),
            1,
            "args: {args:?}, stderr: {}",
            stderr(&output)
        );
        assert!(
            stderr(&output).contains("a hole `?`"),
            "args: {args:?}, stderr: {}",
            stderr(&output)
        );
    }
}
