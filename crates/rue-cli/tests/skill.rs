//! Guards for the agent skill in `skills/rue/`: every `rue` code block in `SKILL.md` compiles,
//! every repo path the skill references exists, and every lint example in `references/lints.md`
//! triggers its lint in the bad column and not in the fixed one.

use std::{
    fs,
    path::{Path, PathBuf},
    process::{Command, Output},
};

const RUE: &str = env!("CARGO_BIN_EXE_rue");

fn repo() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap()
}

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

/// Compiles `source` as a one-file project, returning (exit code, stderr).
fn compile(source: &str) -> (i32, String) {
    let dir = tempfile::tempdir().unwrap();
    fs::create_dir_all(dir.path().join("puzzles")).unwrap();
    fs::write(
        dir.path().join("Rue.toml"),
        "[compiler]\nentrypoint = \"puzzles\"\n",
    )
    .unwrap();
    fs::write(dir.path().join("puzzles/main.rue"), source).unwrap();
    let output = run(dir.path(), &["build"]);
    (code(&output), stderr(&output))
}

/// The ```rue ... ``` blocks of a markdown file.
fn rue_blocks(markdown: &str) -> Vec<String> {
    let mut blocks = Vec::new();
    let mut in_block = false;

    for line in markdown.lines() {
        if line.trim_start().starts_with("```rue") {
            in_block = true;
            blocks.push(String::new());
        } else if in_block && line.trim_start().starts_with("```") {
            in_block = false;
        } else if in_block {
            blocks.last_mut().unwrap().push_str(line);
            blocks.last_mut().unwrap().push('\n');
        }
    }

    blocks
}

#[test]
fn skill_md_rue_blocks_compile() {
    let skill = fs::read_to_string(repo().join("skills/rue/SKILL.md")).unwrap();
    let blocks = rue_blocks(&skill);
    let main_blocks: Vec<&String> = blocks.iter().filter(|b| b.contains("fn main")).collect();
    assert!(
        main_blocks.len() >= 2,
        "SKILL.md should have at least two runnable examples"
    );

    for block in &main_blocks {
        let (exit, stderr) = compile(block);
        assert_eq!(
            exit, 0,
            "SKILL.md block doesn't compile:\n{block}\nstderr: {stderr}"
        );
    }

    // The test-fn example compiles as part of a program with a main
    let test_blocks: Vec<&String> = blocks.iter().filter(|b| !b.contains("fn main")).collect();

    for block in test_blocks {
        let (exit, stderr) = compile(&format!("fn main() -> String {{\n    \"x\"\n}}\n\n{block}"));
        assert_eq!(
            exit, 0,
            "SKILL.md test block doesn't compile:\n{block}\nstderr: {stderr}"
        );
    }
}

#[test]
fn skill_md_paths_exist() {
    let skill = fs::read_to_string(repo().join("skills/rue/SKILL.md")).unwrap();
    let mut checked = 0;

    for word in
        skill.split(|c: char| !(c.is_ascii_alphanumeric() || ['/', '_', '.', '-'].contains(&c)))
    {
        // Repo paths referenced in the skill, like `examples/puzzles/cat.rue`
        if (word.starts_with("examples/")
            || word.starts_with("tests/")
            || word.starts_with("crates/"))
            && word.ends_with(".rue")
            && !word.contains('*')
        {
            assert!(
                repo().join(word).exists(),
                "SKILL.md references {word}, which doesn't exist"
            );
            checked += 1;
        }
    }

    assert!(
        checked >= 5,
        "expected several .rue paths to check, got {checked}"
    );
}

#[test]
fn lints_md_examples_trigger_their_lint() {
    let lints_md = fs::read_to_string(repo().join("skills/rue/references/lints.md")).unwrap();
    let mut checked = 0;

    for line in lints_md.lines() {
        // Rows of the examples table: | `lint` | `bad` | `fixed` |
        let cells: Vec<&str> = line.split('|').map(str::trim).collect();

        if cells.len() == 5
            && cells[1].starts_with('`')
            && cells[2].starts_with('`')
            && cells[3].starts_with('`')
        {
            let lint = cells[1].trim_matches('`');
            let bad = cells[2].trim_matches('`');
            let fixed = cells[3].trim_matches('`');

            if !bad.contains("fn main") {
                continue;
            }

            // Lints are warnings by default, so the bad example compiles but reports the lint
            let (_, stderr) = compile(bad);
            assert!(
                stderr.contains(lint),
                "bad example for `{lint}` doesn't report it:\n{bad}\nstderr: {stderr}"
            );

            let (exit, stderr) = compile(fixed);
            assert_eq!(
                exit, 0,
                "fixed example for `{lint}` doesn't compile:\n{fixed}\nstderr: {stderr}"
            );
            assert!(
                !stderr.contains(lint),
                "fixed example for `{lint}` still reports it:\n{fixed}\nstderr: {stderr}"
            );

            checked += 1;
        }
    }

    assert!(
        checked >= 10,
        "expected at least 10 lint examples, got {checked}"
    );
}
