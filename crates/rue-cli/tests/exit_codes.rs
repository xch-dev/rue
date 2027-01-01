//! A command exits with 0 if it succeeded, 1 if the answer is no, 2 if it was called wrong, and 3
//! if a program ran out of cost.

use std::{fs, path::Path, process::Command};

/// Runs `rue` in the directory, and gives its exit code and what it printed to stderr.
fn run(dir: &Path, args: &[&str]) -> (Option<i32>, String) {
    let output = Command::new(env!("CARGO_BIN_EXE_rue"))
        .args(args)
        .current_dir(dir)
        .output()
        .unwrap();
    (
        output.status.code(),
        String::from_utf8_lossy(&output.stderr).to_string(),
    )
}

/// Checks the exit code of a command, and that it printed the text to stderr.
fn check(dir: &Path, args: &[&str], code: i32, text: &str) {
    let (actual, stderr) = run(dir, args);
    assert_eq!(actual, Some(code), "`rue {}`: {stderr}", args.join(" "));
    assert!(stderr.contains(text), "`rue {}`: {stderr}", args.join(" "));
}

/// A directory with each of the files, which are their names and contents.
fn directory(files: &[(&str, &str)]) -> tempfile::TempDir {
    let dir = tempfile::tempdir().unwrap();

    for (name, text) in files {
        let path = dir.path().join(name);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, text).unwrap();
    }

    dir
}

const MANIFEST: (&str, &str) = ("Rue.toml", "[compiler]\nentrypoint = \"src\"\n");
const PASSES: &str = "test fn passes() {\n    assert 1 == 1;\n}\n";
const FAILS: &str = "test fn fails() {\n    assert sha256(\"a\") == sha256(\"b\");\n}\n";

#[test]
fn success_is_0() {
    let main = format!("fn main() -> Int {{\n    1\n}}\n\n{PASSES}");
    let dir = directory(&[MANIFEST, ("src/main.rue", &main)]);

    for args in [
        &["build"][..],
        &["test"],
        &["fmt", "--check"],
        &["debug", "(q . 1)"],
        &["lints"],
    ] {
        check(dir.path(), args, 0, "");
    }
}

#[test]
fn a_refused_program_is_1() {
    let dir = directory(&[MANIFEST, ("src/main.rue", "fn main()->Int{missing}\n")]);

    check(dir.path(), &["build"], 1, "Undeclared symbol");
    check(dir.path(), &["test"], 1, "Undeclared symbol");
    check(dir.path(), &["fmt", "--check"], 1, "Needs formatting");
    check(dir.path(), &["debug", "(x)"], 1, "clvm raise");

    let dir = directory(&[MANIFEST, ("src/main.rue", FAILS)]);
    check(dir.path(), &["test"], 1, "Test failed");
}

#[test]
fn a_wrong_call_is_2() {
    let dir = directory(&[MANIFEST, ("src/main.rue", PASSES)]);

    for (args, text) in [
        (&["build", "--unknown"][..], "unexpected argument"),
        (&["build", "missing.rue"], "No such file"),
        (&["test", "missing.rue"], "No such file"),
        (&["build"], "No `main` function found"),
        (&["build", "--export", "missing"], "not found"),
        (&["build", "--all", "--export", "a"], "--export"),
        (&["fmt", "missing.rue"], "did not match"),
        (&["init", "."], "already exists"),
        (&["build", "Rue.toml"], "Source not found"),
        (&["build", "src", "--export", "a"], "Source not found"),
        (&["fmt", "Rue.toml"], "Expected a Rue source file"),
        (&["debug", "("], "Error"),
        (&["debug", "--hex", "xyz"], "Error"),
        (&["debug", "(q . 1)", "("], "Error"),
        (
            &["debug", "(q . 1)", "--debug-metadata", "a"],
            "Couldn't read",
        ),
    ] {
        check(dir.path(), args, 2, text);
    }

    let empty = directory(&[]);
    for command in ["build", "test", "fmt"] {
        check(empty.path(), &[command], 2, "No project found");
    }

    let invalid = directory(&[("Rue.toml", "[compiler\n"), ("main.rue", PASSES)]);
    for command in ["build", "test", "fmt"] {
        check(invalid.path(), &[command], 2, "Rue.toml");
        check(invalid.path(), &[command, "main.rue"], 2, "Rue.toml");
    }

    let no_entrypoint = directory(&[MANIFEST]);
    for command in ["build", "test", "fmt"] {
        check(no_entrypoint.path(), &[command], 2, "");
    }

    let other_version = directory(&[
        (
            "Rue.toml",
            "[compiler]\nversion = \"0.0.0\"\nentrypoint = \"src\"\n",
        ),
        ("src/main.rue", PASSES),
    ]);
    for command in ["build", "test"] {
        check(other_version.path(), &[command], 2, "version mismatch");
    }
}

#[test]
fn running_out_of_cost_is_3() {
    let dir = directory(&[MANIFEST, ("src/main.rue", PASSES)]);
    let limit = ["--max-cost", "1"];

    check(
        dir.path(),
        &["debug", "(+ (q . 1) (q . 1))", limit[0], limit[1]],
        3,
        "--max-cost",
    );
    check(dir.path(), &["test", limit[0], limit[1]], 3, "--max-cost");

    // With metadata, the program is run in another way, to show where it was
    fs::write(
        dir.path().join("src/main.rue"),
        "fn main() -> Int {\n    1\n}\n",
    )
    .unwrap();
    check(
        dir.path(),
        &["build", "--debug", "--debug-metadata=main.debug"],
        0,
        "",
    );
    check(
        dir.path(),
        &[
            "debug",
            "(+ (q . 1) (q . 1))",
            "--debug-metadata",
            "main.debug",
            limit[0],
            limit[1],
        ],
        3,
        "--max-cost",
    );
}

/// A test that failed is an answer, so it decides the code even if another test ran out of cost.
#[test]
fn a_failed_test_comes_before_one_that_ran_out_of_cost() {
    let cheap = "test fn fails() {\n    raise \"no\";\n}\n";
    let costly = "test fn costly() {\n    assert sha256(sha256(sha256(\"a\"))) == nil;\n}\n";
    let limit = &["test", "--max-cost", "300"];

    let dir = directory(&[MANIFEST, ("src/main.rue", costly)]);
    check(dir.path(), limit, 3, "--max-cost");

    for source in [format!("{cheap}\n{costly}"), format!("{costly}\n{cheap}")] {
        let dir = directory(&[MANIFEST, ("src/main.rue", &source)]);
        let (code, stderr) = run(dir.path(), limit);
        assert!(stderr.contains("raise"), "{stderr}");
        assert!(stderr.contains("--max-cost"), "{stderr}");
        assert_eq!(code, Some(1), "{stderr}");
    }
}
