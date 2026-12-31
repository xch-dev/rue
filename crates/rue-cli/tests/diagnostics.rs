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
    // `range` of `[line, column]` pairs, the `message`, and optional `notes`, `suggestions`
    // whose `edits` a tool can apply, and `candidates` naming what a missing name might have
    // meant. (Compared as values, so the key order in the text doesn't matter.)
    let expected: Vec<serde_json::Value> = serde_json::from_str(
        r#"[
          {
            "type": "diagnostic",
            "code": "unused_function",
            "severity": "warning",
            "file": "src/main.rue",
            "range": { "start": [1, 4], "end": [1, 10] },
            "message": "Unused function `unused`"
          },
          {
            "type": "diagnostic",
            "code": "E0101",
            "severity": "error",
            "file": "src/main.rue",
            "range": { "start": [6, 9], "end": [6, 12] },
            "message": "`sum` takes the list itself, so its arguments can't be spread",
            "suggestions": [
              {
                "message": "Remove the `...`",
                "applicability": "machine_applicable",
                "edits": [
                  { "file": "src/main.rue", "range": { "start": [6, 9], "end": [6, 12] }, "text": "" }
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

    // A real test failure decides the exit code even when another test ran out of budget
    let dir = tempfile::tempdir().unwrap();
    write_project(
        dir.path(),
        "fn count(n: Int) -> Int {\n    if n == 0 { 0 } else { count(n - 1) }\n}\n\ntest fn heavy() {\n    assert count(5000) == 0;\n}\n\ntest fn bad() {\n    assert 1 == 2;\n}\n",
    );
    let output = run(dir.path(), &["test", "--max-cost", "100000"]);
    assert_eq!(code(&output), 1, "stderr: {}", stderr(&output));

    // A missing entrypoint and a broken `Rue.toml` are a wrong call
    let dir = tempfile::tempdir().unwrap();
    fs::write(
        dir.path().join("Rue.toml"),
        "[compiler]\nentrypoint = \"src\"\n",
    )
    .unwrap();
    assert_eq!(code(&run(dir.path(), &["build"])), 2);

    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), OK_SOURCE);
    fs::write(dir.path().join("Rue.toml"), "[compiler\n").unwrap();
    assert_eq!(code(&run(dir.path(), &["build"])), 2);
    assert_eq!(code(&run(dir.path(), &["debug", "(q . 1)"])), 2);

    // `rue fmt` with a missing path is a wrong call too
    let dir = tempfile::tempdir().unwrap();
    assert_eq!(code(&run(dir.path(), &["fmt", "nope.rue"])), 2);
}

#[test]
fn json_mode_reports_lint_config_and_test_failures_as_json() {
    // An unknown lint in `Rue.toml` is a JSON diagnostic with the lint's name as its code
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), OK_SOURCE);
    fs::write(
        dir.path().join("Rue.toml"),
        "[compiler]\nentrypoint = \"src\"\n\n[lints]\nnot_a_lint = \"warn\"\n",
    )
    .unwrap();

    let output = run(dir.path(), &["build", "--format", "json"]);
    assert_eq!(code(&output), 0, "stderr: {}", stderr(&output));
    let diagnostics = json_lines(&output);
    assert_eq!(diagnostics.len(), 1, "stderr: {}", stderr(&output));
    assert_eq!(diagnostics[0]["code"], "unknown_lint");
    assert_eq!(diagnostics[0]["severity"], "warning");
    assert_eq!(diagnostics[0]["file"], "Rue.toml");

    // A failing test is a JSON record on stderr, and the run is refused
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), FAILING_TEST_SOURCE);
    let output = run(dir.path(), &["test", "--format", "json"]);
    assert_eq!(code(&output), 1);
    let failures: Vec<serde_json::Value> = stderr(&output)
        .lines()
        .filter(|line| line.contains("test_failure"))
        .map(|line| serde_json::from_str(line).unwrap())
        .collect();
    assert_eq!(failures.len(), 1, "stderr: {}", stderr(&output));
    assert_eq!(failures[0]["type"], "test_failure");
    assert_eq!(failures[0]["test"], "fails");
    assert_eq!(failures[0]["file"], "src/main.rue");
    assert_eq!(failures[0]["cost_exceeded"], false);
    assert!(
        failures[0]["message"]
            .as_str()
            .unwrap()
            .contains("assertion failed")
    );

    // A test that runs out of budget says so in the record, and exits 3 when nothing else failed
    let output = run(dir.path(), &["test", "--format", "json", "--max-cost", "1"]);
    assert_eq!(code(&output), 3);
    let failures: Vec<serde_json::Value> = stderr(&output)
        .lines()
        .filter(|line| line.contains("test_failure"))
        .map(|line| serde_json::from_str(line).unwrap())
        .collect();
    assert_eq!(failures.len(), 1, "stderr: {}", stderr(&output));
    assert_eq!(failures[0]["cost_exceeded"], true);
}

#[test]
fn curried_marker_does_not_change_the_program_and_is_validated() {
    // A `#[curried]` parameter compiles to the identical program as the unmarked one
    let marked = "fn main(#[curried] public_key: PublicKey, puzzle_hash: Bytes32, amount: Int) -> List<Condition> {\n    [AggSigMe { public_key, message: puzzle_hash }, CreateCoin { puzzle_hash, amount }]\n}\n";
    let plain = "fn main(public_key: PublicKey, puzzle_hash: Bytes32, amount: Int) -> List<Condition> {\n    [AggSigMe { public_key, message: puzzle_hash }, CreateCoin { puzzle_hash, amount }]\n}\n";

    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), marked);
    let output = run(dir.path(), &["build", "-x"]);
    assert_eq!(code(&output), 0, "stderr: {}", stderr(&output));
    let marked_hex = String::from_utf8_lossy(&output.stdout).to_string();

    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), plain);
    let output = run(dir.path(), &["build", "-x"]);
    assert_eq!(code(&output), 0, "stderr: {}", stderr(&output));
    assert_eq!(
        marked_hex,
        String::from_utf8_lossy(&output.stdout).to_string(),
        "the marker changed the program"
    );

    // On anything but `main` or an exported function it's an error
    let dir = tempfile::tempdir().unwrap();
    write_project(
        dir.path(),
        "fn helper(#[curried] x: Int) -> Int { x }\nfn main() -> Int { helper(1) }\n",
    );
    let output = run(dir.path(), &["build", "--format", "json"]);
    assert_eq!(code(&output), 1);
    assert!(
        stderr(&output).contains("\"code\":\"E0123\""),
        "stderr: {}",
        stderr(&output)
    );

    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), "fn main(#[curried(x)] y: Int) -> Int { y }\n");
    let output = run(dir.path(), &["build", "--format", "json"]);
    assert_eq!(code(&output), 1);
    assert!(
        stderr(&output).contains("\"code\":\"E0124\""),
        "stderr: {}",
        stderr(&output)
    );
}

#[test]
fn curried_is_allowed_on_any_export_and_on_main() {
    // An export of the main file is an entrypoint: the marker is fine there
    let dir = tempfile::tempdir().unwrap();
    write_project(
        dir.path(),
        "export fn spend(#[curried] owner: PublicKey, amount: Int) -> List<Condition> {\n    [AggSigMe { public_key: owner, message: amount as Bytes }]\n}\nfn main() -> Int { 1 }\n",
    );
    let output = run(dir.path(), &["build"]);
    assert_eq!(code(&output), 0, "stderr: {}", stderr(&output));

    // An export of another file is accepted too: the main file can re-export it and
    // build it as the program, and on a function that isn't the marker is inert
    let dir = tempfile::tempdir().unwrap();
    write_project(
        dir.path(),
        "import util::pay;\nfn main(#[curried] owner: Bytes32, key: Bytes32) -> List<Condition> { pay(key, owner) }\n",
    );
    fs::write(
        dir.path().join("src/util.rue"),
        "export fn pay(#[curried] target: Bytes32, owner: Bytes32) -> List<Condition> {\n    [CreateCoin { puzzle_hash: target, amount: 1 }]\n}\n",
    )
    .unwrap();
    let output = run(dir.path(), &["build", "--format", "json"]);
    assert_eq!(code(&output), 0, "stderr: {}", stderr(&output));
    assert!(
        !stderr(&output).contains("\"code\":\"E0123\""),
        "stderr: {}",
        stderr(&output)
    );

    // A private helper is still an error: it can't be built as the program
    let dir = tempfile::tempdir().unwrap();
    write_project(
        dir.path(),
        "fn helper(#[curried] x: Int) -> Int { x }\nfn main() -> Int { helper(1) }\n",
    );
    let output = run(dir.path(), &["build", "--format", "json"]);
    assert_eq!(code(&output), 1);
    assert!(
        stderr(&output).contains("\"code\":\"E0123\""),
        "stderr: {}",
        stderr(&output)
    );

    // A `main` in any file is an entrypoint
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), "fn main() -> Int { util::go(1) }\n");
    fs::write(
        dir.path().join("src/util.rue"),
        "export fn go(x: Int) -> Int { x }\nfn main(#[curried] x: Int) -> Int { go(x) }\n",
    )
    .unwrap();
    let output = run(dir.path(), &["build"]);
    assert_eq!(code(&output), 0, "stderr: {}", stderr(&output));
}

#[test]
fn unchecked_shape_checks_every_files_main_in_a_project() {
    // One directory per puzzle is a normal layout: each file's `main` can be built on its own
    // (`rue build src/vault.rue`, `rue build --all`), so the solution binds to its parameters
    // and the lint must check it, whatever file the project's main file is.
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), "fn main() -> Int { 1 }\n");
    fs::write(
        dir.path().join("src/vault.rue"),
        "fn main(amount: Int) -> Int {\n    if amount == 0 { 1 } else { 2 }\n}\n",
    )
    .unwrap();

    let output = run(dir.path(), &["check"]);
    assert_eq!(code(&output), 0, "stderr: {}", stderr(&output));
    assert_eq!(
        stderr(&output).matches("Warning[unchecked_shape]").count(),
        1,
        "stderr: {}",
        stderr(&output)
    );

    let output = run(dir.path(), &["build", "src/vault.rue"]);
    assert_eq!(
        stderr(&output).matches("Warning[unchecked_shape]").count(),
        1,
        "stderr: {}",
        stderr(&output)
    );

    // A deny gate in CI fails the build
    fs::write(
        dir.path().join("Rue.toml"),
        "[compiler]\nentrypoint = \"src\"\n[lints]\nunchecked_shape = \"deny\"\n",
    )
    .unwrap();
    let output = run(dir.path(), &["build", "src/vault.rue"]);
    assert_eq!(code(&output), 1, "stderr: {}", stderr(&output));
}

#[test]
fn json_mode_emits_debug_records_and_cli_errors() {
    // `debug` statements print as JSON records that appear live, with no ANSI codes
    let dir = tempfile::tempdir().unwrap();
    write_project(
        dir.path(),
        "fn main() -> Int {\n    1\n}\n\ntest fn t() {\n    debug 5;\n}\n",
    );
    let output = Command::new(RUE)
        .args(["test", "--format", "json"])
        .env("CLICOLOR_FORCE", "1")
        .current_dir(dir.path())
        .output()
        .unwrap();
    assert_eq!(code(&output), 0, "stderr: {}", stderr(&output));
    let debug: Vec<serde_json::Value> = stderr(&output)
        .lines()
        .filter(|line| line.contains("\"debug\""))
        .map(|line| serde_json::from_str(line).unwrap())
        .collect();
    assert_eq!(debug.len(), 1, "stderr: {}", stderr(&output));
    assert_eq!(debug[0]["type"], "debug");
    assert_eq!(debug[0]["value"], "5");
    assert!(
        debug[0]["location"]
            .as_str()
            .unwrap()
            .starts_with("main.rue:")
    );
    assert!(
        !stderr(&output).contains('\u{1b}'),
        "ANSI code in JSON mode"
    );

    // A CLI error (not a diagnostic) is a JSON error record, and still exits 2
    let output = run(
        dir.path(),
        &["build", "--export", "nope", "--format", "json"],
    );
    assert_eq!(code(&output), 2);
    let errors = json_lines(&output);
    assert_eq!(errors.len(), 1, "stderr: {}", stderr(&output));
    assert_eq!(errors[0]["type"], "error");
    assert!(
        errors[0]["message"]
            .as_str()
            .unwrap()
            .contains("Export `nope` not found")
    );
}

#[test]
fn lint_config_is_reported_before_early_exits_and_has_openable_paths() {
    // An unknown lint is reported even when the version check fails right after, in both formats
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), OK_SOURCE);
    fs::write(
        dir.path().join("Rue.toml"),
        "[compiler]\nversion = \"0.0.1\"\nentrypoint = \"src\"\n\n[lints]\nfuture_lint = \"warn\"\n",
    )
    .unwrap();

    let output = run(dir.path(), &["build"]);
    assert_eq!(code(&output), 2);
    let err = stderr(&output);
    assert!(
        err.contains("Warning[unknown_lint]: Unknown lint `future_lint` at Rue.toml:6:1"),
        "stderr: {err}"
    );
    assert!(err.contains("Project version mismatch"), "stderr: {err}");

    let output = run(dir.path(), &["build", "--format", "json"]);
    assert_eq!(code(&output), 2);
    let diagnostics = json_lines(&output);
    let unknown = diagnostics
        .iter()
        .find(|d| d["code"] == "unknown_lint")
        .expect("unknown_lint record");
    // The JSON `file` can be opened from where the command ran
    assert_eq!(unknown["file"], "Rue.toml");
    assert!(dir.path().join(unknown["file"].as_str().unwrap()).exists());
    let error = diagnostics
        .iter()
        .find(|d| d["type"] == "error")
        .expect("error record");
    assert!(
        error["message"]
            .as_str()
            .unwrap()
            .contains("Project version mismatch")
    );

    // A rejected lint flag has no made-up location, in both formats
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), OK_SOURCE);
    fs::write(
        dir.path().join("Rue.toml"),
        "[compiler]\nentrypoint = \"src\"\n\n[lints]\nunused_function = \"forbid\"\n",
    )
    .unwrap();

    let output = run(dir.path(), &["build", "-A", "unused_function"]);
    assert_eq!(code(&output), 2);
    let err = stderr(&output);
    assert!(err.contains("forbidden"), "stderr: {err}");
    assert!(!err.contains("at Rue.toml:1:1"), "stderr: {err}");

    let output = run(
        dir.path(),
        &["build", "-A", "unused_function", "--format", "json"],
    );
    assert_eq!(code(&output), 2);
    let diagnostics = json_lines(&output);
    assert_eq!(diagnostics.len(), 1, "stderr: {}", stderr(&output));
    assert!(
        diagnostics[0].get("file").is_none(),
        "no made-up file: {diagnostics:?}"
    );
    assert!(
        diagnostics[0].get("range").is_none(),
        "no made-up range: {diagnostics:?}"
    );

    // A missing entrypoint still reports lint configuration problems first
    let dir = tempfile::tempdir().unwrap();
    fs::write(
        dir.path().join("Rue.toml"),
        "[compiler]\nentrypoint = \"nosuch\"\n\n[lints]\nfuture_lint = \"warn\"\n",
    )
    .unwrap();
    let output = run(dir.path(), &["build"]);
    assert_eq!(code(&output), 2);
    let err = stderr(&output);
    assert!(err.contains("Warning[unknown_lint]"), "stderr: {err}");
    assert!(err.contains("doesn't exist"), "stderr: {err}");
}

#[test]
fn manifest_path_opens_from_a_subdirectory() {
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), OK_SOURCE);
    fs::write(
        dir.path().join("Rue.toml"),
        "[compiler]\nentrypoint = \"src\"\n\n[lints]\nnot_a_lint = \"warn\"\n",
    )
    .unwrap();

    let cwd = dir.path().join("src");
    let output = run(&cwd, &["build", "--format", "json"]);
    assert_eq!(code(&output), 0, "stderr: {}", stderr(&output));
    let diagnostics = json_lines(&output);
    let file = diagnostics[0]["file"].as_str().unwrap();
    assert!(cwd.join(file).exists(), "can't open `{file}` from src/");
}

#[test]
fn duplicate_export_is_refused() {
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), OK_SOURCE);
    fs::write(
        dir.path().join("Rue.toml"),
        "[compiler]\nentrypoint = \"src\"\ndist_dir = \"dist\"\n",
    )
    .unwrap();
    for name in ["a", "b"] {
        fs::create_dir(dir.path().join("src").join(name)).unwrap();
        fs::write(dir.path().join("src").join(name).join("x.rue"), OK_SOURCE).unwrap();
    }

    let output = run(dir.path(), &["build", "--all", "--format", "json"]);
    assert_eq!(code(&output), 1, "stderr: {}", stderr(&output));
    assert_eq!(json_lines(&output)[0]["type"], "error");
}

#[test]
fn debug_records_appear_while_the_test_runs() {
    use std::{
        io::{BufRead, BufReader},
        process::Stdio,
        time::Instant,
    };

    let dir = tempfile::tempdir().unwrap();
    write_project(
        dir.path(),
        "fn main() -> Int {\n    1\n}\n\nfn spin(n: Int) -> Int {\n    if n == 0 { 0 } else { spin(n + 1) }\n}\n\ntest fn slow() {\n    debug 42;\n    assert spin(1) == 0;\n}\n",
    );

    // Run the binary once before measuring, so process startup (which can dominate a freshly
    // linked binary) isn't counted against the record's arrival time
    Command::new(RUE)
        .arg("lints")
        .stdout(Stdio::null())
        .stderr(Stdio::null())
        .status()
        .unwrap();

    // Run the binary once before measuring, so process startup (which can dominate a freshly
    // linked binary) isn't counted against the record's arrival time
    Command::new(RUE)
        .arg("lints")
        .stdout(Stdio::null())
        .stderr(Stdio::null())
        .status()
        .unwrap();

    let start = Instant::now();
    let mut child = Command::new(RUE)
        .args(["test", "--format", "json", "--max-cost", "1000000000"])
        .current_dir(dir.path())
        .stdout(Stdio::null())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    let mut line = String::new();
    let mut reader = BufReader::new(child.stderr.take().unwrap());
    reader.read_line(&mut line).unwrap();
    let first = start.elapsed();
    std::io::copy(&mut reader, &mut std::io::sink()).unwrap();
    child.wait().unwrap();
    let total = start.elapsed();

    let record: serde_json::Value = serde_json::from_str(&line).unwrap();
    assert_eq!(record["type"], "debug");
    // The failing test runs twice (once more for its trace), so a record that's held back until
    // the first run ends appears about halfway through
    assert!(first < total / 4, "{first:?} of {total:?}");
}

#[test]
fn unreachable_code_regressions_are_covered() {
    // Code before a diverging statement is reachable and must not be reported, and no suggestion
    // may have an inverted range (which panicked `apply_edits`)
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), "fn main() -> Int {\n    1\n    return 2;\n}\n");
    let output = run(dir.path(), &["build", "--format", "json"]);
    let diagnostics = json_lines(&output);
    assert!(
        diagnostics.iter().all(|d| d["code"] != "unreachable_code"),
        "stderr: {}",
        stderr(&output)
    );

    // Genuine unreachable code is still reported, with a note that has a location and a
    // suggestion whose range is ordered
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), "fn main() -> Int {\n    return 2;\n    1\n}\n");
    let output = run(dir.path(), &["build", "--format", "json"]);
    let diagnostics = json_lines(&output);
    let unreachable = diagnostics
        .iter()
        .find(|d| d["code"] == "unreachable_code")
        .expect("unreachable_code record");
    let note = &unreachable["notes"][0];
    assert!(
        note["location"]["file"].is_string(),
        "note has a location: {unreachable}"
    );
    assert!(note["location"]["range"]["start"].is_array());
    for suggestion in unreachable["suggestions"].as_array().unwrap() {
        for edit in suggestion["edits"].as_array().unwrap() {
            let range = &edit["range"];
            // A range is ordered if (start line, start col) <= (end line, end col)
            let to_pair = |v: &serde_json::Value| (v[0].as_u64().unwrap(), v[1].as_u64().unwrap());
            assert!(
                to_pair(&range["start"]) <= to_pair(&range["end"]),
                "inverted edit range: {edit}"
            );
        }
    }
}

#[test]
fn lowering_too_deep_is_a_json_diagnostic() {
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), OK_SOURCE);
    let stress = concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../../tests/stress/lowering_too_deep.rue"
    );
    let output = run(dir.path(), &["build", "--format", "json", stress]);
    assert_eq!(code(&output), 1, "stderr: {}", stderr(&output));
    let diagnostics = json_lines(&output);
    assert!(
        diagnostics
            .iter()
            .any(|d| d["code"] == "E0112" && d["type"] == "diagnostic"),
        "stderr: {}",
        stderr(&output)
    );
}

/// Diagnostics that name something missing list what it could have meant: a `candidates` array
/// in JSON, and a `note:` line in the human format.
#[test]
fn json_format_lists_candidate_names() {
    let dir = tempfile::tempdir().unwrap();
    write_project(
        dir.path(),
        "struct Point {\n    x: Int,\n    y: Int,\n}\n\nfn main() -> Int {\n    let p = Point { x: 1, y: 2 };\n    p.xs\n}\n",
    );

    let output = run(dir.path(), &["build", "--format", "json"]);
    assert_eq!(code(&output), 1, "stderr: {}", stderr(&output));
    let diagnostics = json_lines(&output);
    let error = diagnostics
        .iter()
        .find(|d| d["code"] == "E0066")
        .unwrap_or_else(|| panic!("no unknown-field diagnostic: {}", stderr(&output)));
    // `y` is two edits from `xs`, so only `x` is close enough to suggest
    assert_eq!(error["candidates"], serde_json::json!(["x"]));

    let output = run(dir.path(), &["build"]);
    assert_eq!(code(&output), 1);
    assert!(
        stderr(&output).contains("note: did you mean `x`?"),
        "stderr: {}",
        stderr(&output)
    );
}

/// `candidates` in JSON covers undeclared symbols and types and unresolved imports, not just
/// unknown fields.
#[test]
fn json_format_lists_candidates_for_symbols_types_and_imports() {
    let dir = tempfile::tempdir().unwrap();
    write_project(
        dir.path(),
        "import lib::{alpha, alph};\n\nfn main() -> Int {\n    let x = alphh();\n    let _y: lib::Confi = 0;\n    alpha() + x\n}\n",
    );
    fs::write(
        dir.path().join("src/lib.rue"),
        "export fn alpha() -> Int {\n    1\n}\n\nexport struct Config {\n    host: Bytes,\n    port: Int,\n}\n",
    )
    .unwrap();

    let output = run(dir.path(), &["build", "--format", "json"]);
    assert_eq!(code(&output), 1, "stderr: {}", stderr(&output));
    let diagnostics = json_lines(&output);

    let candidates = |code: &str| -> serde_json::Value {
        diagnostics
            .iter()
            .find(|d| d["code"] == code)
            .unwrap_or_else(|| panic!("no {code} diagnostic: {}", stderr(&output)))["candidates"]
            .clone()
    };

    // The unresolved import is suggested what the module exports
    assert_eq!(candidates("E0113"), serde_json::json!(["alpha"]));
    // The undeclared symbol is suggested close matches in scope
    assert_eq!(candidates("E0032"), serde_json::json!(["alpha"]));
    // The undeclared type through a module is suggested what the module exports
    assert_eq!(candidates("E0033"), serde_json::json!(["Config"]));
}

/// `rue init` also writes an `AGENTS.md` pointing agents at the Rue skill, and `rue explain`
/// prints the cause and fix for a code or lint name, from the same source as the skill's
/// reference tables.
#[test]
fn init_writes_agents_md_and_explain_prints_the_table_row() {
    let dir = tempfile::tempdir().unwrap();
    let output = run(dir.path(), &["init"]);
    assert_eq!(code(&output), 0, "stderr: {}", stderr(&output));

    let agents = fs::read_to_string(dir.path().join("AGENTS.md")).unwrap();
    assert!(
        agents.contains("skills/rue/SKILL.md"),
        "AGENTS.md: {agents}"
    );
    assert!(agents.contains("Rue is not Rust"), "AGENTS.md: {agents}");

    // The project init creates builds and tests
    assert_eq!(code(&run(dir.path(), &["test"])), 0);

    let output = run(dir.path(), &["explain", "E0066"]);
    assert_eq!(code(&output), 0);
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(stdout.contains("E0066: Unknown field"), "stdout: {stdout}");
    assert!(stdout.contains("Cause:"), "stdout: {stdout}");

    let output = run(dir.path(), &["explain", "unused_binding"]);
    assert_eq!(code(&output), 0);
    assert!(String::from_utf8_lossy(&output.stdout).contains("unused_binding (lint"));

    // An unknown code is a wrong call, with each suggestion listed once (the lint variant of
    // DiagnosticKind has a lint name as its code, which must not be suggested twice)
    let output = run(dir.path(), &["explain", "unused_functio"]);
    assert_eq!(code(&output), 2);
    let stderr = stderr(&output);
    assert!(
        stderr.contains("did you mean `unused_function`?"),
        "stderr: {stderr}"
    );
    assert_eq!(
        stderr.matches("unused_function").count(),
        1,
        "duplicate suggestion: {stderr}"
    );
    assert_eq!(code(&run(dir.path(), &["explain", "E9999"])), 2);
}

/// `rue init` keeps an existing `AGENTS.md` instead of overwriting it.
#[test]
fn init_keeps_an_existing_agents_md() {
    let dir = tempfile::tempdir().unwrap();
    fs::write(dir.path().join("AGENTS.md"), "# my own notes\n").unwrap();

    let output = run(dir.path(), &["init"]);
    assert_eq!(code(&output), 0, "stderr: {}", stderr(&output));
    assert!(
        stderr(&output).contains("Kept the existing AGENTS.md"),
        "stderr: {}",
        stderr(&output)
    );
    assert_eq!(
        fs::read_to_string(dir.path().join("AGENTS.md")).unwrap(),
        "# my own notes\n"
    );
}
