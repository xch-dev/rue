//! `rue fmt` formats every file that it can, and fails if there's one that it can't.

use std::{fs, path::Path, process::Command};

const FORMATTED: &str = "fn main() -> Int {\n    1\n}\n";
const UNFORMATTED: &str = "fn main()->Int{\n1\n}\n";

/// Runs `rue fmt` on the directory, and gives its exit code and what it printed to stderr.
fn run(dir: &Path, args: &[&str]) -> (Option<i32>, String) {
    let output = Command::new(env!("CARGO_BIN_EXE_rue"))
        .args(["fmt", "."])
        .args(args)
        .current_dir(dir)
        .output()
        .unwrap();
    (
        output.status.code(),
        String::from_utf8_lossy(&output.stderr).to_string(),
    )
}

#[test]
fn formats_the_other_files_after_one_that_cannot_be_read() {
    let dir = tempfile::tempdir().unwrap();
    let path = |name| dir.path().join(name);

    // The files are formatted in order, so there's one on either side of the one that fails
    fs::write(path("a.rue"), UNFORMATTED).unwrap();
    fs::write(path("b.rue"), [0xff, 0xfe]).unwrap();
    fs::write(path("c.rue"), format!("{UNFORMATTED}{}", " ".repeat(100))).unwrap();

    let (code, stderr) = run(dir.path(), &["--check"]);
    assert_eq!(code, Some(1), "{stderr}");
    assert!(stderr.contains("Failed to read"), "{stderr}");
    assert!(stderr.contains("Needs formatting: a.rue"), "{stderr}");
    assert!(stderr.contains("Needs formatting: c.rue"), "{stderr}");
    assert_eq!(fs::read_to_string(path("a.rue")).unwrap(), UNFORMATTED);

    let (code, stderr) = run(dir.path(), &[]);
    assert_eq!(code, Some(1), "{stderr}");
    assert!(stderr.contains("Failed to read"), "{stderr}");
    assert!(stderr.contains("b.rue"), "{stderr}");
    assert_eq!(fs::read_to_string(path("a.rue")).unwrap(), FORMATTED);
    assert_eq!(fs::read(path("b.rue")).unwrap(), [0xff, 0xfe]);
    assert_eq!(fs::read_to_string(path("c.rue")).unwrap(), FORMATTED);

    // The file that failed is enough to fail the check, though the others are formatted now
    let (code, stderr) = run(dir.path(), &["--check"]);
    assert_eq!(code, Some(1), "{stderr}");
    assert!(!stderr.contains("Needs formatting"), "{stderr}");
}

#[test]
fn formats_the_other_files_after_one_that_cannot_be_written() {
    let dir = tempfile::tempdir().unwrap();
    let path = |name| dir.path().join(name);

    for name in ["a.rue", "b.rue", "c.rue"] {
        fs::write(path(name), UNFORMATTED).unwrap();
    }

    let mut permissions = fs::metadata(path("b.rue")).unwrap().permissions();
    permissions.set_readonly(true);
    fs::set_permissions(path("b.rue"), permissions).unwrap();

    // Some users can write to files that are read-only
    if fs::OpenOptions::new()
        .write(true)
        .open(path("b.rue"))
        .is_ok()
    {
        return;
    }

    let (code, stderr) = run(dir.path(), &[]);
    assert_eq!(code, Some(1), "{stderr}");
    assert!(stderr.contains("Failed to write"), "{stderr}");
    assert_eq!(fs::read_to_string(path("a.rue")).unwrap(), FORMATTED);
    assert_eq!(fs::read_to_string(path("b.rue")).unwrap(), UNFORMATTED);
    assert_eq!(fs::read_to_string(path("c.rue")).unwrap(), FORMATTED);
}

#[test]
fn check_fails_for_pending_changes_but_skips_syntax_errors() {
    let dir = tempfile::tempdir().unwrap();
    let good = dir.path().join("good.rue");
    let bad = dir.path().join("bad.rue");
    fs::write(&good, UNFORMATTED).unwrap();
    fs::write(&bad, "fn incomplete(").unwrap();

    let (code, stderr) = run(dir.path(), &["--check"]);
    assert_eq!(code, Some(1), "{stderr}");
    assert!(stderr.contains("Needs formatting: good.rue"), "{stderr}");
    assert_eq!(fs::read_to_string(&good).unwrap(), UNFORMATTED);
    for args in [&[][..], &["--check"][..]] {
        let (code, stderr) = run(dir.path(), args);
        assert_eq!(code, Some(0), "{stderr}");
        assert!(stderr.contains("Skipped bad.rue"), "{stderr}");
        assert_eq!(fs::read_to_string(&bad).unwrap(), "fn incomplete(");
    }
    assert_eq!(fs::read_to_string(good).unwrap(), FORMATTED);
}

#[test]
fn invalid_configuration_stops_the_batch_before_writing() {
    let dir = tempfile::tempdir().unwrap();
    let pending = dir.path().join("a.rue");
    fs::write(&pending, UNFORMATTED).unwrap();
    let nested = dir.path().join("b");
    fs::create_dir(&nested).unwrap();
    fs::write(nested.join("Rue.toml"), "[compiler").unwrap();
    fs::write(nested.join("main.rue"), UNFORMATTED).unwrap();

    let (code, stderr) = run(dir.path(), &[]);
    assert_eq!(code, Some(1), "{stderr}");
    assert!(stderr.contains("Failed to resolve project"), "{stderr}");
    assert!(stderr.contains("Rue.toml"), "{stderr}");
    assert_eq!(fs::read_to_string(pending).unwrap(), UNFORMATTED);
}
