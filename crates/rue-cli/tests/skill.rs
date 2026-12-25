//! Guards for the agent skill in `skills/rue/`: every `rue` code block in the skill's markdown
//! files compiles, every repo path the skill references exists (files and directories), and every
//! lint example in `references/lints.md` matches `lint_example` in `rue-diagnostic`, triggers its
//! lint in the bad column and not in the fixed one.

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

/// The skill's markdown files, which the guards scan for code blocks and repo paths.
fn skill_markdown() -> Vec<(String, String)> {
    let dir = repo().join("skills/rue");
    let mut files = vec![("SKILL.md".to_string(), dir.join("SKILL.md"))];

    for entry in fs::read_dir(dir.join("references")).unwrap() {
        let path = entry.unwrap().path();

        if path.extension().is_some_and(|ext| ext == "md") {
            files.push((
                format!("references/{}", path.file_name().unwrap().to_string_lossy()),
                path,
            ));
        }
    }

    files
        .into_iter()
        .map(|(name, path)| (name, fs::read_to_string(path).unwrap()))
        .collect()
}

#[test]
fn skill_md_rue_blocks_compile() {
    let mut main_blocks = 0;
    let mut other_blocks = 0;

    for (file, markdown) in skill_markdown() {
        let blocks = rue_blocks(&markdown);

        for block in &blocks {
            if block.contains("fn main") {
                main_blocks += 1;
                let (exit, stderr) = compile(block);
                assert_eq!(
                    exit, 0,
                    "{file} block doesn't compile:\n{block}\nstderr: {stderr}"
                );
            } else {
                other_blocks += 1;
                // Blocks without a main (like a test fn) compile as part of a program with one
                let (exit, stderr) =
                    compile(&format!("fn main() -> String {{\n    \"x\"\n}}\n\n{block}"));
                assert_eq!(
                    exit, 0,
                    "{file} block doesn't compile:\n{block}\nstderr: {stderr}"
                );
            }
        }
    }

    assert!(
        main_blocks >= 2,
        "the skill should have at least two runnable examples, got {main_blocks}"
    );
    assert!(
        other_blocks >= 1,
        "the skill should have at least one non-main block, got {other_blocks}"
    );
}

#[test]
fn skill_md_paths_exist() {
    let mut checked = 0;

    for (file, markdown) in skill_markdown() {
        for word in markdown
            .split(|c: char| !(c.is_ascii_alphanumeric() || ['/', '_', '.', '-'].contains(&c)))
        {
            if !(word.starts_with("examples/")
                || word.starts_with("tests/")
                || word.starts_with("crates/"))
                || word.contains('*')
            {
                continue;
            }

            // Repo paths referenced in the skill, like `examples/puzzles/cat.rue` (a file) or
            // `tests/chia_puzzles/cat_puzzles/` (a directory)
            if word.ends_with('/') {
                let dir = word.trim_end_matches('/');
                assert!(
                    repo().join(dir).is_dir(),
                    "{file} references {word}, which isn't a directory"
                );
            } else if word.ends_with(".rue") {
                assert!(
                    repo().join(word).is_file(),
                    "{file} references {word}, which doesn't exist"
                );
            } else {
                continue;
            }

            checked += 1;
        }
    }

    assert!(
        checked >= 10,
        "expected several repo paths to check, got {checked}"
    );
}

/// The examples table row for a lint, as `lints_md` renders it: `|` in the examples is escaped.
fn lint_row(lint: &str, bad: &str, fixed: &str) -> String {
    let cell = |s: &str| s.replace('|', "\\|");
    format!(
        "| `{lint}` | `{}` | `{}` |",
        cell(&bad.replace('\n', " ")),
        cell(&fixed.replace('\n', " "))
    )
}

#[test]
fn lints_md_examples_trigger_their_lint() {
    let lints_md = fs::read_to_string(repo().join("skills/rue/references/lints.md")).unwrap();
    let mut checked = 0;

    // The examples come from `lint_example`, the same source as `rue explain-code`, and the table must
    // contain each one verbatim, so the docs can't drift from the CLI
    for lint in rue_diagnostic::Lint::ALL {
        let Some((bad, fixed)) = rue_diagnostic::lint_example(*lint) else {
            continue;
        };

        let row = lint_row(lint.name(), bad, fixed);
        assert!(
            lints_md.contains(&row),
            "lints.md is missing the example row for `{}`:\n{row}",
            lint.name()
        );

        // Lints are warnings by default, so the bad example compiles but reports the lint
        let (_, stderr) = compile(bad);
        assert!(
            stderr.contains(lint.name()),
            "bad example for `{}` doesn't report it:\n{bad}\nstderr: {stderr}",
            lint.name()
        );

        let (exit, stderr) = compile(fixed);
        assert_eq!(
            exit,
            0,
            "fixed example for `{}` doesn't compile:\n{fixed}\nstderr: {stderr}",
            lint.name()
        );
        assert!(
            !stderr.contains(lint.name()),
            "fixed example for `{}` still reports it:\n{fixed}\nstderr: {stderr}",
            lint.name()
        );

        checked += 1;
    }

    assert!(
        checked >= 10,
        "expected at least 10 lint examples, got {checked}"
    );
}
