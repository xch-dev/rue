use std::{
    collections::BTreeSet,
    env, fs,
    io::Write,
    path::{Path, PathBuf},
    process,
};

use anyhow::{Context, Error, Result};

use crate::wrong_call;
use clap::Parser;
use colored::Colorize;
use glob::glob;
use rue_formatter::{FormatError, FormatOptions, format_source};
use rue_options::find_project;
use walkdir::WalkDir;

#[derive(Debug, Parser)]
pub struct FmtArgs {
    #[clap(value_name = "PATH_OR_GLOB")]
    paths: Vec<String>,
    #[clap(long)]
    check: bool,
}

pub fn format(args: &FmtArgs) -> Result<()> {
    if !format_files(args, format_source)? {
        process::exit(1);
    }

    Ok(())
}

/// Formats or checks the files with the given function, and returns whether it succeeded for all of
/// them.
fn format_files(
    args: &FmtArgs,
    format_source: impl Fn(&str, &FormatOptions) -> Result<String, FormatError>,
) -> Result<bool> {
    let current_dir = env::current_dir()
        .map_err(|error| wrong_call(format!("{error}")))?
        .canonicalize()
        .map_err(|error| wrong_call(format!("{error}")))?;
    let targets = resolve_targets(&args.paths, &current_dir)?;
    let mut pending = Vec::new();

    // A file that can't be read, formatted or written shouldn't prevent formatting the rest of the
    // files, but it's still a failure
    let mut failed = false;
    let mut fail = |error: Error| {
        eprintln!("Error: {error:?}");
        failed = true;
    };

    for path in targets {
        let source = match fs::read_to_string(&path) {
            Ok(source) => source,
            Err(error) => {
                fail(Error::new(error).context(format!("Failed to read {}", path.display())));
                continue;
            }
        };
        let options = find_project(&path, false)
            .map_err(|error| {
                wrong_call(format!(
                    "Failed to resolve project for {}: {error}",
                    path.display()
                ))
            })?
            .map_or_else(FormatOptions::default, |project| project.format_options);
        let formatted = match format_source(&source, &options) {
            Ok(formatted) => formatted,
            // Files with syntax errors can't be formatted either, but the compiler reports those
            Err(FormatError::Parse { .. }) => {
                eprintln!(
                    "{}",
                    format!(
                        "Skipped {}, since it contains syntax errors",
                        display_path(&path, &current_dir)
                    )
                    .yellow()
                    .bold()
                );
                continue;
            }
            Err(error) => {
                fail(Error::new(error).context(format!("Failed to format {}", path.display())));
                continue;
            }
        };
        if formatted != source {
            pending.push((path, formatted));
        }
    }

    if args.check {
        for (path, _) in &pending {
            eprintln!(
                "{}",
                format!("Needs formatting: {}", display_path(path, &current_dir))
                    .yellow()
                    .bold()
            );
        }
        return Ok(!failed && pending.is_empty());
    }

    write_files(pending, &current_dir, fail, |mut file, text| {
        file.write_all(text.as_bytes())?;
        // Only shorten the file after all the text has been written.
        file.set_len(text.len() as u64)
    })?;
    Ok(!failed)
}

fn write_files(
    pending: Vec<(PathBuf, String)>,
    current_dir: &Path,
    mut fail: impl FnMut(Error),
    write: impl Fn(fs::File, &str) -> std::io::Result<()>,
) -> Result<()> {
    for (path, formatted) in pending {
        let file = match fs::OpenOptions::new().write(true).open(&path) {
            Ok(file) => file,
            Err(error) => {
                fail(Error::new(error).context(format!("Failed to write {}", path.display())));
                continue;
            }
        };
        // Once a write starts, an error such as a full disk could leave a partial file.
        // Stop before risking another one.
        write(file, &formatted).with_context(|| {
            format!(
                "Stopped formatting because writing {} failed. Check this file for partial changes.",
                path.display()
            )
        })?;
        println!(
            "{}",
            format!("Formatted {}", display_path(&path, current_dir))
                .green()
                .bold()
        );
    }

    Ok(())
}

fn resolve_targets(inputs: &[String], current_dir: &Path) -> Result<Vec<PathBuf>> {
    let mut targets = BTreeSet::new();

    if inputs.is_empty() {
        let project =
            find_project(current_dir, false).map_err(|error| wrong_call(format!("{error}")))?;
        let Some(project) = project else {
            return Err(wrong_call("No project found"));
        };
        collect_path(&project.entrypoint, &mut targets)
            .map_err(|error| wrong_call(format!("{error}")))?;
    } else {
        for input in inputs {
            let path = current_dir.join(input);
            if path.exists() {
                if !collect_path(&path, &mut targets)? {
                    return Err(wrong_call(format!("No Rue files found for `{input}`")));
                }
                continue;
            }

            let pattern = if Path::new(input).is_absolute() {
                input.clone()
            } else {
                current_dir.join(input).to_string_lossy().into_owned()
            };
            let mut matched = false;
            let mut found_rue = false;
            let entries = glob(&pattern)
                .map_err(|error| wrong_call(format!("Invalid glob pattern `{input}`: {error}")))?;

            for entry in entries {
                let path = entry.map_err(|error| {
                    wrong_call(format!("Failed to expand glob pattern `{input}`: {error}"))
                })?;
                matched = true;
                found_rue |= collect_path(&path, &mut targets)?;
            }
            if !matched {
                return Err(wrong_call(format!(
                    "Path or glob `{input}` did not match any paths"
                )));
            }
            if !found_rue {
                return Err(wrong_call(format!("No Rue files found for `{input}`")));
            }
        }
    }

    if targets.is_empty() {
        return Err(wrong_call("No Rue files found"));
    }

    Ok(targets.into_iter().collect())
}

fn collect_path(path: &Path, targets: &mut BTreeSet<PathBuf>) -> Result<bool> {
    if path.is_file() {
        if !is_rue_file(path) {
            return Err(wrong_call(format!(
                "Expected a Rue source file, found {}",
                path.display()
            )));
        }
        targets.insert(
            path.canonicalize()
                .map_err(|error| wrong_call(format!("{error}")))?,
        );
        return Ok(true);
    }

    if !path.is_dir() {
        return Err(wrong_call(format!(
            "Path does not exist: {}",
            path.display()
        )));
    }

    let mut found_rue = false;
    for entry in WalkDir::new(path).follow_links(false) {
        let entry = entry.with_context(|| format!("Failed to walk {}", path.display()))?;
        if entry.file_type().is_file() && is_rue_file(entry.path()) {
            targets.insert(entry.path().canonicalize()?);
            found_rue = true;
        }
    }

    Ok(found_rue)
}

fn is_rue_file(path: &Path) -> bool {
    path.extension().is_some_and(|extension| extension == "rue")
}

fn display_path(path: &Path, current_dir: &Path) -> String {
    path.strip_prefix(current_dir)
        .unwrap_or(path)
        .display()
        .to_string()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn stops_after_a_partial_write() {
        let dir = tempfile::tempdir().unwrap();
        let first = dir.path().join("first.rue");
        let next = dir.path().join("next.rue");
        for path in [&first, &next] {
            fs::write(path, "original").unwrap();
        }
        let pending = vec![
            (first.clone(), "changed".to_string()),
            (next.clone(), "changed".to_string()),
        ];
        let error = write_files(
            pending,
            dir.path(),
            |error| panic!("{error}"),
            |mut file, _| {
                file.write_all(b"X")?;
                Err(std::io::Error::other("disk full"))
            },
        )
        .unwrap_err();
        assert!(error.to_string().contains("first.rue"), "{error}");
        assert!(error.to_string().contains("partial changes"), "{error}");
        assert_eq!(fs::read_to_string(first).unwrap(), "Xriginal");
        assert_eq!(fs::read_to_string(next).unwrap(), "original");
    }

    #[test]
    fn formats_the_other_files_after_one_that_the_formatter_refuses() {
        const FORMATTED: &str = "fn main() -> Int {\n    1\n}\n";
        const UNFORMATTED: &str = "fn main()->Int{1}";
        const REFUSED: &str = "fn refused() {}";

        let dir = tempfile::tempdir().unwrap();
        let path = |name| dir.path().join(name);

        // The files are formatted in order, so there's one on either side of the one that fails
        fs::write(path("a.rue"), UNFORMATTED).unwrap();
        fs::write(path("b.rue"), REFUSED).unwrap();
        fs::write(path("c.rue"), UNFORMATTED).unwrap();

        let format = |check| {
            let args = FmtArgs {
                paths: vec![dir.path().to_string_lossy().into_owned()],
                check,
            };
            format_files(&args, |source, options| {
                if source == REFUSED {
                    Err(FormatError::Internal("refused".to_string()))
                } else {
                    format_source(source, options)
                }
            })
            .unwrap()
        };

        assert!(!format(false));
        assert_eq!(fs::read_to_string(path("a.rue")).unwrap(), FORMATTED);
        assert_eq!(fs::read_to_string(path("b.rue")).unwrap(), REFUSED);
        assert_eq!(fs::read_to_string(path("c.rue")).unwrap(), FORMATTED);

        // The other files are formatted now, but the one that was refused still fails the check
        assert!(!format(true));
        fs::remove_file(path("b.rue")).unwrap();
        assert!(format(true));
    }
}
