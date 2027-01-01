//! Times how long the compiler takes to report the diagnostics of a program, which is what an
//! editor waits for after each change. CI compares it before and after a pull request, to
//! catch a change that makes compiling much slower.

use std::{
    collections::HashMap,
    fmt::Write,
    path::Path,
    sync::Arc,
    time::{Duration, Instant},
};

use anyhow::Result;
use rue_compiler::{Compiler, File, FileTree};
use rue_diagnostic::{Source, SourceKind};
use rue_options::CompilerOptions;

use crate::{TestFile, TestJob, collect_test_files, read_snapshot};

/// How many times each program is compiled. The fastest is what counts, since anything else that
/// runs on the machine only makes it slower.
const RUNS: usize = 5;

/// Compiles each example whose name contains the filter, two large generated programs and an empty
/// program, without generating code. Prints how long each took, and then the total.
pub fn run(base_path: &Path, filter: Option<&str>) -> Result<Duration> {
    let mut jobs = Vec::new();
    collect_test_files(&base_path.join("examples"), filter, &mut jobs)?;
    jobs.sort_by(|a, b| a.name.cmp(&b.name));

    let mut total = Duration::ZERO;

    for job in &jobs {
        total += time(&job.name, || compile_example(job))?;
    }

    for (name, source) in [
        // Only the standard library is compiled
        ("(empty)", String::new()),
        ("(large)", large_program(250)),
        ("(errors)", program_with_errors(200)),
    ] {
        if crate::matches_filter(filter, name) {
            total += time(name, || compile_source(&source))?;
        }
    }

    println!("total_seconds: {:.3}", total.as_secs_f64());
    Ok(total)
}

/// Runs the function a few times, and prints and returns how long the fastest took.
fn time(name: &str, compile: impl Fn() -> Result<Compiler>) -> Result<Duration> {
    let mut fastest = Duration::MAX;

    for _ in 0..RUNS {
        let start = Instant::now();
        let compiler = compile()?;
        fastest = fastest.min(start.elapsed());
        drop(compiler);
    }

    println!("{name}: {:.3}", fastest.as_secs_f64());
    Ok(fastest)
}

/// Compiles an example for the target that its snapshot sets.
fn compile_example(job: &TestJob) -> Result<Compiler> {
    let snapshot = job.path.with_extension("yaml");
    let file = if snapshot.try_exists()? {
        read_snapshot(&snapshot)?
    } else {
        TestFile::default()
    };

    let mut ctx = Compiler::new(CompilerOptions {
        operand_limits: file.operand_limits.unwrap_or(!file.hard_fork_2),
        hard_fork_2: file.hard_fork_2,
        ..CompilerOptions::default()
    });
    FileTree::compile_path(&mut ctx, &source_path(job), &mut HashMap::new())?;
    Ok(ctx)
}

/// The file or directory that the test compiles.
fn source_path(job: &TestJob) -> std::path::PathBuf {
    if job.is_dir {
        job.path.with_extension("")
    } else {
        job.path.with_extension("rue")
    }
}

#[allow(clippy::unnecessary_wraps)]
fn compile_source(source: &str) -> Result<Compiler> {
    let mut ctx = Compiler::new(CompilerOptions::default());
    let source = Source::new(Arc::from(source), SourceKind::File("main.rue".to_string()));
    let tree = FileTree::File(File::new(&mut ctx, "main".to_string(), source));
    tree.compile(&mut ctx);
    Ok(ctx)
}

/// A program without errors, where `main` calls each of the functions.
fn large_program(functions: usize) -> String {
    let mut source = String::new();
    let mut calls = String::from("0");

    for i in 0..functions {
        write!(
            source,
            "fn f{i}(x: Int) -> Int {{\n    let y = x * {i} + 1;\n    \
             if y > 1000 {{ y - {i} }} else {{ y + {i} }}\n}}\n\n"
        )
        .unwrap();
        write!(calls, " + f{i}(x)").unwrap();
    }

    write!(source, "fn main(x: Int) -> Int {{\n    {calls}\n}}\n").unwrap();
    source
}

/// A program with a type error in each of its bindings.
fn program_with_errors(errors: usize) -> String {
    let mut source = String::from("fn main() -> Int {\n");

    for i in 0..errors {
        writeln!(source, "    let v{i}: Int = \"{i}\";").unwrap();
    }

    source.push_str("    0\n}\n");
    source
}

#[cfg(test)]
mod tests {
    use rue_diagnostic::DiagnosticSeverity;

    use super::*;

    fn errors(source: &str) -> usize {
        compile_source(source)
            .unwrap()
            .take_diagnostics()
            .iter()
            .filter(|diagnostic| diagnostic.severity == DiagnosticSeverity::Error)
            .count()
    }

    /// The generated programs do what they're for. If one stopped at a syntax error, it wouldn't
    /// take any time.
    #[test]
    fn generated_programs_compile_as_expected() {
        let mut ctx = compile_source(&large_program(250)).unwrap();
        assert!(ctx.take_diagnostics().is_empty());
        assert_eq!(errors(&program_with_errors(200)), 200);
    }

    #[test]
    fn examples_are_found_and_compiled() {
        let base_path = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
        let mut jobs = Vec::new();
        collect_test_files(&base_path.join("examples"), None, &mut jobs).unwrap();
        assert!(!jobs.is_empty());

        for job in &jobs {
            let diagnostics = compile_example(job).unwrap().take_diagnostics();
            assert!(
                diagnostics
                    .iter()
                    .all(|diagnostic| diagnostic.severity != DiagnosticSeverity::Error),
                "{} has errors",
                job.name
            );
        }
    }
}
