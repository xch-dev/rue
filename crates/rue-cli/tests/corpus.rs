//! The JSON diagnostics format (`--format json`), the stable diagnostic codes and the exit
//! codes, checked against the real Rue code in this repo: every `.rue` file under `tests/`,
//! `examples/` and the standard library, plus every project under `tests/projects/`.
//!
//! For each one, `rue build --format json` (and `rue test --format json`, if it has tests) must
//! print one JSON object per stderr line, each diagnostic with a registered code, a severity, a
//! message, an existing file, in-bounds ranges, and `candidates` (when present) a deduplicated
//! list of at most 8 names. The exit code must follow from what was reported, and the human format
//! must report the same diagnostics, in the same order.

use std::{
    collections::HashSet,
    fs,
    path::{Path, PathBuf},
    process::{Command, Output},
    thread,
};

use rue_diagnostic::{DiagnosticKind, Lint};
use serde_json::Value;

const RUE: &str = env!("CARGO_BIN_EXE_rue");

/// The only error that isn't a diagnostic in the corpus: many files only have tests or exports.
const NO_MAIN: &str = "No `main` function found";

/// The repository root, from this crate's manifest.
fn repo() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap()
}

fn run(cwd: &Path, args: &[&str]) -> Output {
    Command::new(RUE)
        .args(args)
        .current_dir(cwd)
        // The human format is compared as plain text
        .env_remove("CLICOLOR_FORCE")
        .output()
        .unwrap()
}

/// Every `.rue` file under a directory, recursively.
fn rue_files(dir: &Path, out: &mut Vec<PathBuf>) {
    for entry in fs::read_dir(dir).unwrap() {
        let path = entry.unwrap().path();

        if path.is_dir() {
            rue_files(&path, out);
        } else if path.extension().is_some_and(|ext| ext == "rue") {
            out.push(path);
        }
    }
}

/// Every code a diagnostic can have: the `E` codes, and the lint names.
fn registered_codes() -> HashSet<&'static str> {
    DiagnosticKind::ALL
        .iter()
        .map(|(_, kind)| kind.code())
        .chain(Lint::ALL.iter().map(|lint| lint.name()))
        .collect()
}

/// Whether a `[line, column]` position, both from 1, is in the source or right at its end.
fn position(value: &Value, lines: &[&str]) -> Option<(usize, usize)> {
    let [line, column] = value.as_array()?.as_slice() else {
        return None;
    };
    let line = usize::try_from(line.as_u64()?).ok()?;
    let column = usize::try_from(column.as_u64()?).ok()?;
    let text = lines.get(line.checked_sub(1)?)?;

    (1..=text.chars().count() + 1)
        .contains(&column)
        .then_some((line, column))
}

/// Checks that something with a `file` and a `range` points at real source.
fn check_location(location: &Value, cwd: &Path) -> Result<(), String> {
    let file = location["file"].as_str().ok_or("no `file`")?;
    let source = fs::read_to_string(cwd.join(file)).map_err(|error| format!("{file}: {error}"))?;
    let lines: Vec<&str> = source.split('\n').collect();
    let range = &location["range"];

    match (
        position(&range["start"], &lines),
        position(&range["end"], &lines),
    ) {
        (Some(start), Some(end)) if start <= end => Ok(()),
        _ => Err(format!("range {range} is out of bounds in {file}")),
    }
}

fn check_diagnostic(
    record: &Value,
    codes: &HashSet<&'static str>,
    cwd: &Path,
) -> Result<(), String> {
    let code = record["code"].as_str().unwrap_or_default();

    if !codes.contains(code) {
        return Err(format!("code `{code}` is not in the registry"));
    }

    if !matches!(record["severity"].as_str(), Some("error" | "warning")) {
        return Err("bad severity".to_string());
    }

    if record["message"].as_str().is_none_or(str::is_empty) {
        return Err("no message".to_string());
    }

    check_location(record, cwd)?;

    for note in record["notes"].as_array().into_iter().flatten() {
        if let Some(location) = note.get("location") {
            check_location(location, cwd)?;
        }
    }

    for suggestion in record["suggestions"].as_array().into_iter().flatten() {
        for edit in suggestion["edits"].as_array().ok_or("no edits")? {
            check_location(edit, cwd)?;
        }
    }

    if let Some(candidates) = record.get("candidates") {
        let candidates = candidates.as_array().ok_or("bad `candidates`")?;
        let names: HashSet<&str> = candidates
            .iter()
            .filter_map(Value::as_str)
            .filter(|name| !name.is_empty())
            .collect();

        // A name that's empty, repeated or not a string makes the set smaller than the list
        if !(1..=8).contains(&candidates.len()) || names.len() != candidates.len() {
            return Err("bad `candidates`".to_string());
        }
    }

    Ok(())
}

/// Checks the records on stderr and the exit code of a command run with `--format json`, and
/// returns the records.
fn check_json(
    output: &Output,
    codes: &HashSet<&'static str>,
    cwd: &Path,
    ctx: &str,
    problems: &mut Vec<String>,
) -> Vec<Value> {
    let mut records = Vec::new();
    // What the exit code should be, from what's reported
    let (mut refused, mut wrong_call, mut budget_ran_out) = (false, false, false);

    for line in String::from_utf8_lossy(&output.stderr).lines() {
        let record: Value = match serde_json::from_str(line) {
            Ok(record) => record,
            Err(error) => {
                problems.push(format!("{ctx}: stderr line is not JSON ({error}): {line}"));
                continue;
            }
        };

        let result = match record["type"].as_str() {
            Some("diagnostic") => {
                refused |= record["severity"] == "error";
                check_diagnostic(&record, codes, cwd)
            }
            Some("error") => {
                wrong_call = true;
                if record["message"]
                    .as_str()
                    .is_some_and(|message| message.starts_with(NO_MAIN))
                {
                    Ok(())
                } else {
                    Err("unexpected error".to_string())
                }
            }
            Some("test_failure") => {
                match record["cost_exceeded"].as_bool() {
                    Some(true) => budget_ran_out = true,
                    _ => refused = true,
                }
                if ["test", "file", "message"]
                    .iter()
                    .all(|key| record[key].is_string())
                    && record["cost_exceeded"].is_boolean()
                {
                    Ok(())
                } else {
                    Err("bad test failure".to_string())
                }
            }
            Some("debug") if record["location"].is_string() && record["value"].is_string() => {
                Ok(())
            }
            Some("test_summary")
                if record["tests"].is_u64()
                    && record["failed"].is_u64()
                    && record["failed"].as_u64().unwrap() <= record["tests"].as_u64().unwrap() =>
            {
                Ok(())
            }
            _ => Err("unknown record".to_string()),
        };

        if let Err(problem) = result {
            problems.push(format!("{ctx}: {problem}: {line}"));
        }

        records.push(record);
    }

    let expected = if refused {
        1
    } else if wrong_call {
        2
    } else if budget_ran_out {
        3
    } else {
        0
    };

    if output.status.code() != Some(expected) {
        problems.push(format!(
            "{ctx}: {}, but the records on stderr mean {expected}",
            output.status
        ));
    }

    records
}

/// Checks that the human format reports the same things as the records of the JSON format.
fn check_human(
    human: &Output,
    json: &Output,
    records: &[Value],
    ctx: &str,
    problems: &mut Vec<String>,
) {
    if human.status.code() != json.status.code() {
        problems.push(format!(
            "{ctx}: human format: {}, JSON format: {}",
            human.status, json.status
        ));
    }

    let stderr = String::from_utf8_lossy(&human.stderr);
    let lines: Vec<&str> = stderr
        .lines()
        .filter(|line| line.starts_with("Error") || line.starts_with("Warning"))
        .collect();

    if lines.len() != records.len() {
        problems.push(format!(
            "{ctx}: human and JSON formats disagree ({} vs {})",
            lines.len(),
            records.len()
        ));
    }

    for (line, record) in lines.iter().zip(records) {
        let message = record["message"].as_str().unwrap_or_default();
        let code = record["code"].as_str().unwrap_or_default();
        let severity = if record["severity"] == "warning" {
            "Warning"
        } else {
            "Error"
        };
        let lint = if Lint::ALL.iter().any(|lint| lint.name() == code) {
            format!("[{code}]")
        } else {
            String::new()
        };
        let start = &record["range"]["start"];
        let end = if record["type"] == "diagnostic" {
            format!(":{}:{}", start[0], start[1])
        } else {
            String::new()
        };

        if !line.starts_with(&format!("{severity}{lint}: {message}")) || !line.ends_with(&end) {
            problems.push(format!(
                "{ctx}: human and JSON formats disagree: {line} vs {record}"
            ));
        }
    }
}

/// Checks a file, or the project in `cwd`: builds it in both formats, and tests it if it has any
/// tests. Returns how many diagnostics have candidates.
fn check(
    cwd: &Path,
    file: Option<&str>,
    has_tests: bool,
    codes: &HashSet<&'static str>,
    ctx: &str,
    problems: &mut Vec<String>,
) -> usize {
    let args = |args: &[&'static str]| -> Vec<String> {
        args.iter()
            .copied()
            .chain(file)
            .map(str::to_string)
            .collect()
    };
    let run = |list: &[&'static str]| {
        let args = args(list);
        run(cwd, &args.iter().map(String::as_str).collect::<Vec<_>>())
    };

    let json = run(&["build", "--format", "json"]);
    let records = check_json(&json, codes, cwd, ctx, problems);
    check_human(&run(&["build"]), &json, &records, ctx, problems);

    if has_tests {
        let output = run(&["test", "--format", "json"]);
        check_json(&output, codes, cwd, &format!("{ctx} (test)"), problems);
    }

    records
        .iter()
        .filter(|record| record.get("candidates").is_some())
        .count()
}

#[test]
fn json_diagnostics_are_valid_over_the_whole_corpus() {
    let repo = &repo();
    let codes = &registered_codes();
    let projects_dir = repo.join("tests/projects");

    let mut files = Vec::new();
    for dir in ["tests", "examples", "crates/rue-compiler/src/std"] {
        rue_files(&repo.join(dir), &mut files);
    }
    // The projects under tests/projects/ are checked as whole projects
    files.retain(|file| !file.starts_with(&projects_dir));
    assert!(
        files.len() > 500,
        "the corpus should be large: {}",
        files.len()
    );

    let projects: Vec<PathBuf> = fs::read_dir(&projects_dir)
        .unwrap()
        .map(|entry| entry.unwrap().path())
        .filter(|path| path.is_dir())
        .collect();
    assert!(
        projects.len() > 30,
        "there should be many projects: {}",
        projects.len()
    );

    let mut targets = [files, projects].concat();
    targets.sort();

    // Each target spawns a few processes, so they're checked in parallel
    let (problems, with_candidates) = thread::scope(|scope| {
        let threads: Vec<_> = targets
            .chunks(16)
            .map(|chunk| {
                scope.spawn(move || {
                    let mut problems = Vec::new();
                    let mut with_candidates = 0;

                    for target in chunk {
                        let relative = target.strip_prefix(repo).unwrap().to_str().unwrap();

                        with_candidates += if target.is_dir() {
                            check(target, None, false, codes, relative, &mut problems)
                        } else {
                            let has_tests = fs::read_to_string(target)
                                .unwrap()
                                .lines()
                                .any(|line| line.starts_with("test fn "));
                            let file = Some(relative);
                            check(repo, file, has_tests, codes, relative, &mut problems)
                        };
                    }

                    (problems, with_candidates)
                })
            })
            .collect();

        threads
            .into_iter()
            .map(|thread| thread.join().unwrap())
            .fold((Vec::new(), 0), |(mut problems, count), (more, n)| {
                problems.extend(more);
                (problems, count + n)
            })
    });

    assert!(
        problems.is_empty(),
        "{} corpus failures:\n{}",
        problems.len(),
        problems.join("\n")
    );
    assert!(
        with_candidates > 0,
        "no diagnostic in the corpus has `candidates`"
    );
}
