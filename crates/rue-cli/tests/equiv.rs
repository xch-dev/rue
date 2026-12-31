//! `rue equiv` exit codes and output, checked on small projects written to a temporary
//! directory: flag mismatches between source sides are a wrong call, function-typed parameters
//! produce a note, compile errors and invalid hex exit 2, and identical programs exit 0.

use std::{
    fs,
    path::Path,
    process::{Command, Output},
};

const RUE: &str = env!("CARGO_BIN_EXE_rue");

const SIMPLE_SOURCE: &str = "fn main(x: Int) -> Int {\n    x + 1\n}\n";

const FUNCTION_PARAM_SOURCE: &str = "type Mapper = fn(x: Int) -> Int;\n\nfn apply(f: Mapper, x: Int) -> Int {\n    f(x)\n}\n\nfn main(f: Mapper, x: Int) -> Int {\n    apply(f, x)\n}\n";

const COMPILE_ERROR_SOURCE: &str = "fn main(x: Int) -> Int {\n    x + \"not an int\"\n}\n";

fn run(dir: &Path, args: &[&str]) -> Output {
    Command::new(RUE)
        .args(args)
        .current_dir(dir)
        .env_remove("CLICOLOR_FORCE")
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

/// Writes a project with the given source and optional extra Rue.toml lines.
fn write_project(dir: &Path, source: &str, toml_extra: &str) {
    fs::create_dir_all(dir.join("src")).unwrap();
    fs::write(
        dir.join("Rue.toml"),
        format!("[compiler]\nentrypoint = \"src\"\n{toml_extra}"),
    )
    .unwrap();
    fs::write(dir.join("src/main.rue"), source).unwrap();
}

/// Builds a project and returns the program hex.
fn build_hex(dir: &Path) -> String {
    let output = run(dir, &["build", "-x"]);
    assert_eq!(code(&output), 0, "stderr: {}", stderr(&output));
    stdout(&output).trim().to_string()
}

#[test]
fn identical_programs_exit_0() {
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), SIMPLE_SOURCE, "");
    let hex = build_hex(dir.path());
    let hex_file = dir.path().join("program.hex");
    fs::write(&hex_file, &hex).unwrap();

    // Same source file on both sides: identical programs
    let output = run(dir.path(), &["equiv", "src/main.rue", "src/main.rue"]);
    assert_eq!(code(&output), 0, "stderr: {}", stderr(&output));
    assert!(
        stdout(&output).contains("identical"),
        "stdout: {}",
        stdout(&output)
    );
}

#[test]
fn both_hex_is_a_wrong_call() {
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), SIMPLE_SOURCE, "");
    let hex = build_hex(dir.path());
    let hex_file = dir.path().join("program.hex");
    fs::write(&hex_file, &hex).unwrap();

    // A different program, so the identical shortcut doesn't fire first
    let other_dir = dir.path().join("other");
    write_project(&other_dir, "fn main(x: Int) -> Int {\n    x + 2\n}\n", "");
    let other_hex = build_hex(&other_dir);
    let other_hex_file = dir.path().join("other.hex");
    fs::write(&other_hex_file, &other_hex).unwrap();

    let output = run(
        dir.path(),
        &[
            "equiv",
            hex_file.to_str().unwrap(),
            other_hex_file.to_str().unwrap(),
        ],
    );
    assert_eq!(code(&output), 2, "stderr: {}", stderr(&output));
    assert!(
        stderr(&output).contains("Both sides are hex files"),
        "stderr: {}",
        stderr(&output)
    );
}

#[test]
fn different_flags_between_source_sides_exit_2() {
    let dir = tempfile::tempdir().unwrap();
    let lim_dir = dir.path().join("lim");
    let free_dir = dir.path().join("free");

    // Same source, but one project turns operand_limits off and the other uses the default
    // (which is on). The default changed to `true`, so `operand_limits = true` would match
    // the default and produce no mismatch.
    write_project(&lim_dir, SIMPLE_SOURCE, "operand_limits = false\n");
    write_project(&free_dir, SIMPLE_SOURCE, "");

    let output = run(
        dir.path(),
        &[
            "equiv",
            lim_dir.join("src/main.rue").to_str().unwrap(),
            free_dir.join("src/main.rue").to_str().unwrap(),
        ],
    );
    assert_eq!(code(&output), 2, "stderr: {}", stderr(&output));
    assert!(
        stderr(&output).contains("different CLVM flags"),
        "stderr: {}",
        stderr(&output)
    );
}

#[test]
fn compile_error_exits_2_not_1() {
    let dir = tempfile::tempdir().unwrap();
    let bad_dir = dir.path().join("bad");
    let good_dir = dir.path().join("good");
    write_project(&bad_dir, COMPILE_ERROR_SOURCE, "");
    write_project(&good_dir, SIMPLE_SOURCE, "");

    let output = run(
        dir.path(),
        &[
            "equiv",
            bad_dir.join("src/main.rue").to_str().unwrap(),
            good_dir.join("src/main.rue").to_str().unwrap(),
        ],
    );
    // A compile error is a wrong call (exit 2), not a difference (exit 1)
    assert_eq!(code(&output), 2, "stderr: {}", stderr(&output));
}

#[test]
fn invalid_hex_exits_2() {
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), SIMPLE_SOURCE, "");
    let bad_hex = dir.path().join("bad.hex");
    fs::write(&bad_hex, "not valid hex at all").unwrap();

    let output = run(
        dir.path(),
        &["equiv", "src/main.rue", bad_hex.to_str().unwrap()],
    );
    assert_eq!(code(&output), 2, "stderr: {}", stderr(&output));
    assert!(
        stderr(&output).contains("Invalid hex"),
        "stderr: {}",
        stderr(&output)
    );
}

#[test]
fn invalid_clvm_in_hex_exits_2() {
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), SIMPLE_SOURCE, "");
    // Valid hex bytes that don't parse as CLVM: 0xff is an invalid CLVM atom length prefix
    let bad_clvm = dir.path().join("bad_clvm.hex");
    fs::write(&bad_clvm, "ff").unwrap();

    let output = run(
        dir.path(),
        &["equiv", "src/main.rue", bad_clvm.to_str().unwrap()],
    );
    assert_eq!(code(&output), 2, "stderr: {}", stderr(&output));
    assert!(
        stderr(&output).contains("Invalid CLVM"),
        "stderr: {}",
        stderr(&output)
    );
}

#[test]
fn function_type_parameter_prints_a_note() {
    let dir = tempfile::tempdir().unwrap();
    let dir_a = dir.path().join("a");
    let dir_b = dir.path().join("b");
    write_project(&dir_a, FUNCTION_PARAM_SOURCE, "");
    // A slightly different program so the identical shortcut doesn't fire
    write_project(
        &dir_b,
        &FUNCTION_PARAM_SOURCE.replace("apply(f, x)", "apply(f, x) + 0"),
        "",
    );

    let output = run(
        dir.path(),
        &[
            "equiv",
            dir_a.join("src/main.rue").to_str().unwrap(),
            dir_b.join("src/main.rue").to_str().unwrap(),
            "--runs",
            "10",
        ],
    );
    // The note about function-typed parameters goes to stderr
    let stderr_text = stderr(&output);
    assert!(
        stderr_text.contains("function type"),
        "expected function type note in stderr, got: {stderr_text}"
    );
}

#[test]
fn missing_file_exits_2() {
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), SIMPLE_SOURCE, "");

    let output = run(dir.path(), &["equiv", "src/main.rue", "nonexistent.hex"]);
    assert_eq!(code(&output), 2, "stderr: {}", stderr(&output));
    assert!(
        stderr(&output).contains("Cannot read"),
        "stderr: {}",
        stderr(&output)
    );
}
