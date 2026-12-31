//! `rue equiv` exit codes and output, checked on small projects written to a temporary
//! directory: flag mismatches between source sides are a wrong call, function-typed parameters
//! produce a note, compile errors and invalid hex exit 2, and identical programs exit 0. A
//! difference exits 1 with commands that show it again, and too little compared exits 3.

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
    // And after the result
    assert!(
        stdout(&output).contains("function type"),
        "{}",
        stdout(&output)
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

/// Compares two files with the sources, and returns the exit code, stdout and stderr.
fn compare(reference: &str, other: &str, flags: &[&str]) -> (i32, String, String) {
    let dir = tempfile::tempdir().unwrap();
    fs::write(dir.path().join("a.rue"), reference).unwrap();
    fs::write(dir.path().join("b.rue"), other).unwrap();
    let mut args = vec!["equiv", "a.rue", "b.rue"];
    args.extend(flags);
    let output = run(dir.path(), &args);
    (code(&output), stdout(&output), stderr(&output))
}

#[test]
fn a_difference_exits_1_with_its_solution() {
    let (code, stdout, stderr) = compare(
        "fn main(#[curried] y: Int, x: Int) -> Int { x + y }",
        "fn main(#[curried] y: Int, x: Int) -> Int { x - y }",
        &["--runs", "50"],
    );
    assert_eq!(code, 1, "{stdout}{stderr}");
    assert!(stdout.contains("different: "), "{stdout}");
    assert!(stdout.contains("curried y = "), "{stdout}");
    // As CLVM text, and not as Rust's `Debug`
    assert!(stdout.contains("solution: ("), "{stdout}");
    assert!(!stdout.contains("Atom("), "{stdout}");
}

#[test]
fn a_function_inside_a_pair_prints_a_note() {
    let source = |end: &str| {
        format!("fn main(p: (fn(x: Int) -> Int, Int)) -> Int {{ let f = p.first; f(p.rest){end} }}")
    };
    let (_, stdout, stderr) = compare(&source(""), &source(" + 1"), &["--runs", "10"]);
    assert!(
        stderr.contains("`p` have a function type"),
        "{stdout}{stderr}"
    );
}

#[test]
fn what_only_the_other_side_accepts_is_a_difference_whatever_the_seed() {
    // Malformed solutions fail one side or the other, depending on the curried value, and mostly
    // the other side, which is allowed
    let source = |operator: &str| {
        format!(
            "fn main(#[curried] y: Int, x: Bytes) -> Int {{ if (x as Any) is (Any, Any) {{ if y {operator} 50 {{ assert sha256(x) != sha256(\"zz\"); 1 }} else {{ 1 }} }} else {{ 1 }} }}"
        )
    };
    for seed in ["0", "1", "2"] {
        let flags = ["--malformed", "--seed", seed];
        for (reference, other) in [("==", "!="), ("!=", "==")] {
            let (code, stdout, stderr) = compare(&source(reference), &source(other), &flags);
            assert_eq!(code, 1, "seed {seed}: {stdout}{stderr}");
            assert!(stdout.contains("the other side accepted"), "{stdout}");
        }
    }
}

#[test]
fn what_only_the_reference_accepts_is_allowed_for_malformed_solutions() {
    let strict = "fn main(x: Bytes) -> Int { if (x as Any) is (Any, Any) { assert sha256(x) != sha256(\"zz\"); 1 } else { 2 } }";
    let (code, stdout, stderr) = compare(
        "fn main(x: Bytes) -> Int { if (x as Any) is (Any, Any) { 1 } else { 2 } }",
        strict,
        &["--malformed"],
    );
    assert_eq!(code, 0, "{stdout}{stderr}");
    assert!(stdout.contains("allowed: "), "{stdout}");
    assert!(!stdout.contains("allowed: 0 "), "{stdout}");
    assert!(stdout.contains("same: "), "{stdout}");
}

#[test]
fn different_parameter_types_exit_2() {
    let int = "fn main(x: Int) -> Int { if x == 0 { 0 } else if x == 1 { 1 } else { 3 } }";
    let bool = "fn main(x: Bool) -> Int { if x { 1 } else { 0 } }";
    let spread = "fn main(x: Int, ...r: Any) -> Int { if r is (Any, Any) { 666 } else { x } }";
    let two = "fn main(x: Int, y: Int) -> Int { x + y }";

    for (reference, other) in [(int, bool), (int, spread), (int, two)] {
        for (reference, other) in [(reference, other), (other, reference)] {
            let (code, stdout, stderr) = compare(reference, other, &[]);
            assert_eq!(code, 2, "{stdout}{stderr}");
            assert!(stderr.contains("different types"), "{stderr}");
            assert!(
                stderr.contains("main(x: Int)") || other == two || reference == two,
                "{stderr}"
            );
        }
    }

    // The same name for different types
    let point = |ty: &str, value: &str| {
        format!("struct P {{ x: {ty} }} fn main(p: P) -> Int {{ let _x = p.x; {value} }}")
    };
    let (code, _, stderr) = compare(&point("Int", "1"), &point("Bool", "2"), &[]);
    assert_eq!(code, 2, "{stderr}");
    assert!(stderr.contains("declared differently"), "{stderr}");
}

#[test]
fn renamed_parameters_and_types_are_compared() {
    let (code, stdout, stderr) = compare(
        "struct P { x: Int, y: Int } fn main(p: P, l: List<Int>) -> Int { if l is nil { p.x } else { p.y } }",
        "struct Q { a: Int, b: Int } type L = List<Int>; fn main(q: Q, m: L) -> Int { if m is nil { q.a - 0 } else { 0 + q.b } }",
        &["--runs", "200"],
    );
    assert_eq!(code, 0, "{stdout}{stderr}");
}

#[test]
fn nothing_compared_exits_3() {
    let (code, stdout, stderr) = compare(
        "fn main(x: Int) -> Int { assert x == 987654321987654321; x }",
        "fn main(x: Int) -> Int { assert x == 987654321987654321; x + 1 }",
        &["--runs", "100"],
    );
    assert_eq!(code, 3, "{stdout}{stderr}");
    assert!(stdout.contains("no run compared"), "{stdout}");
}

#[test]
fn mostly_inconclusive_runs_exit_3() {
    // Except for 0, the outputs are different and too large to read
    let source = |leaf: &str| {
        format!(
            "fn main(x: Int) -> Any {{ if x == 0 {{ 7 }} else {{ grow(18, {leaf}) }} }}\nfn grow(n: Int, v: Any) -> Any {{ if n == 0 {{ v }} else {{ grow(n - 1, (v, v)) }} }}"
        )
    };
    let (code, stdout, stderr) = compare(&source("1"), &source("2"), &["--runs", "100"]);
    assert_eq!(code, 3, "{stdout}{stderr}");
    assert!(stdout.contains("outnumber"), "{stdout}");
}

#[test]
fn a_result_of_few_runs_says_so() {
    let (reference, other) = (
        "fn main(x: Int, y: Int) -> Int { x + y }",
        "fn main(x: Int, y: Int) -> Int { y - (0 - x) }",
    );
    for flags in [&["--runs", "5"][..], &["--max-total-cost", "1"]] {
        let (code, stdout, stderr) = compare(reference, other, flags);
        assert_eq!(code, 0, "{stdout}{stderr}");
        assert!(stdout.contains("rests on only"), "{stdout}");
    }
    let (_, stdout, _) = compare(reference, other, &["--runs", "100"]);
    assert!(!stdout.contains("rests on only"), "{stdout}");
}

#[test]
fn a_side_that_cannot_be_loaded_exits_2() {
    use std::fmt::Write;

    let dir = tempfile::tempdir().unwrap();
    fs::write(dir.path().join("good.rue"), SIMPLE_SOURCE).unwrap();
    fs::write(
        dir.path().join("not_utf8.rue"),
        b"fn main() -> Int { 1 } // \xff",
    )
    .unwrap();
    // Too deeply nested to generate code for
    let mut chain = "fn main(x: Int) -> Int { f0(x) }\n".to_string();
    for index in 0..1000 {
        writeln!(
            chain,
            "fn f{index}(x: Int) -> Int {{ f{}(x) + 1 }}",
            index + 1
        )
        .unwrap();
    }
    chain.push_str("fn f1000(x: Int) -> Int { x }\n");
    fs::write(dir.path().join("chain.rue"), chain).unwrap();

    for (file, message) in [("not_utf8.rue", "not_utf8.rue"), ("chain.rue", "too deep")] {
        for args in [["equiv", file, "good.rue"], ["equiv", "good.rue", file]] {
            let output = run(dir.path(), &args);
            assert_eq!(code(&output), 2, "{file}: {}", stderr(&output));
            assert!(stderr(&output).contains(message), "{}", stderr(&output));
        }
    }
}

/// Runs the replay commands in a shell, as they're printed, and checks that each shows the output
/// that's printed above it.
#[cfg(unix)]
fn check_replays(dir: &Path, stdout: &str) {
    let bin = Path::new(RUE).parent().unwrap();
    let path = format!("{}:{}", bin.display(), std::env::var("PATH").unwrap());
    let lines: Vec<&str> = stdout.lines().map(str::trim).collect();
    let mut replayed = 0;

    for pair in lines.windows(2) {
        let Some(command) = pair[1].strip_prefix("replay: ") else {
            continue;
        };
        let (_, expected) = pair[0].split_once(": output ").unwrap();
        let output = Command::new("sh")
            .args(["-c", command])
            .current_dir(dir)
            .env("PATH", &path)
            .output()
            .unwrap();
        assert_eq!(
            String::from_utf8_lossy(&output.stdout).trim(),
            expected,
            "{command}\n{}",
            stderr(&output)
        );
        replayed += 1;
    }

    assert!(replayed >= 2, "{stdout}");
}

#[cfg(unix)]
#[test]
fn both_sides_replay_as_printed() {
    let dir = tempfile::tempdir().unwrap();
    let dir = dir.path();
    fs::write(dir.join("a b.rue"), "fn main(x: Int) -> Int { x + 1 }").unwrap();
    fs::write(dir.join("-c.rue"), "fn main(x: Int) -> Int { x + 2 }").unwrap();
    let hex = stdout(&run(dir, &["build", "-x", "a b.rue"]));
    let hex = hex.trim();
    fs::write(dir.join("plain.hex"), format!("{hex}\n")).unwrap();
    let (start, end) = hex.split_at(6);
    fs::write(dir.join("split it.hex"), format!("0x{start}\n{end}\n")).unwrap();

    for reference in ["a b.rue", "plain.hex", "split it.hex"] {
        let output = run(dir, &["equiv", "--runs", "20", "--", reference, "-c.rue"]);
        assert_eq!(code(&output), 1, "{}", stderr(&output));
        check_replays(dir, &stdout(&output));
    }
}

#[cfg(unix)]
#[test]
fn replays_have_the_flags_of_the_target() {
    // The operand is too long with the limits, which are on by default
    let source = |end: &str| {
        format!(
            "fn main(x: Int) -> Int {{ (x * (0x{} as Int)){end} }}",
            "11".repeat(300)
        )
    };

    // From the command line
    let dir = tempfile::tempdir().unwrap();
    fs::write(dir.path().join("a.rue"), source("")).unwrap();
    fs::write(dir.path().join("b.rue"), source(" + 1")).unwrap();
    let args = ["equiv", "a.rue", "b.rue", "--runs", "20"];
    let output = run(dir.path(), &[&args[..], &["--no-operand-limits"]].concat());
    assert_eq!(code(&output), 1, "{}", stderr(&output));
    check_replays(dir.path(), &stdout(&output));

    // From projects that `rue debug` isn't run in
    for (name, end) in [("a", ""), ("b", " + 1")] {
        write_project(
            &dir.path().join(name),
            &source(end),
            "operand_limits = false\n",
        );
    }
    let output = run(
        dir.path(),
        &["equiv", "a/src/main.rue", "b/src/main.rue", "--runs", "20"],
    );
    assert_eq!(code(&output), 1, "{}", stderr(&output));
    check_replays(dir.path(), &stdout(&output));
}
