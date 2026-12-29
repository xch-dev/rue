use std::collections::BTreeMap;
use std::collections::HashMap;
use std::collections::HashSet;
use std::env;
use std::fmt::Write;
use std::fs;
use std::io::Write as _;
use std::num::NonZeroUsize;
use std::path::{Path, PathBuf};
use std::process;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::thread;
use std::time::Instant;

use anyhow::{Context, Result};
use clvm_utils::tree_hash;
use clvmr::error::EvalErr;
use clvmr::{Allocator, ChiaDialect, NodePtr, run_program, serde::node_to_bytes};
use indexmap::IndexMap;
use rue_attack::Target;
use rue_clvm::{assemble_for, disassemble_program_for, disassemble_value};
use rue_compiler::normalize_path;
use rue_compiler::{CompiledTest, Compiler, Error, FileTree};
use rue_diagnostic::{Diagnostic, DiagnosticSeverity, SourceKind};
use rue_equiv::{CompareConfig, Entrypoint, compare};
use rue_formatter::{FormatError, FormatOptions, format_source};
use rue_hir::{Hir, Symbol, SymbolId};
use rue_lir::{COST_PER_BYTE, ClvmTarget, DebugDialect};
use rue_options::CompilerOptions;
use serde::{Deserialize, Serialize};
use serde_json::{Map, Value};

const USAGE: &str = "\
Usage: rue-tests [--bless | --time] [FILTER]

Checks the .yaml snapshots under tests/ and examples/, std_tests.yaml, the puzzle-variant
corpus in tests/variants/ against its corpus.yaml, and the formatting of the .rue files in
tests/, examples/ and crates/rue-compiler/src/std/. Reports each difference and exits 1 if there
are any, without changing files.

Arguments:
  [FILTER]  Only run the tests whose name contains FILTER, and only check the formatting of
            files whose path contains it. std_tests.yaml is always checked

Options:
  --bless     Rewrite the snapshots and reformat the .rue files to match the current output
  --time      Only compile the examples, the speed/ files and the standard library (no
              codegen, test runs or snapshot checks) and print each one's wall-clock time and
              `total_seconds: ...`, which CI's speed job compares against the same command on main
  -h, --help  Print this message";

#[derive(Debug, Default, Clone, PartialEq, Eq)]
struct Args {
    bless: bool,
    filter: Option<String>,
    help: bool,
    time: bool,
}

fn parse_args(args: impl IntoIterator<Item = String>) -> Result<Args, String> {
    let mut parsed = Args::default();

    for arg in args {
        match arg.as_str() {
            "--bless" => parsed.bless = true,
            "--time" => parsed.time = true,
            "-h" | "--help" => parsed.help = true,
            _ if arg.starts_with('-') => return Err(format!("unknown option `{arg}`")),
            _ if parsed.filter.is_some() => {
                return Err(format!(
                    "unexpected argument `{arg}`, only one filter is allowed"
                ));
            }
            _ => parsed.filter = Some(arg),
        }
    }

    if parsed.bless && parsed.time {
        return Err("--bless and --time can't be used together".to_string());
    }

    Ok(parsed)
}

fn matches_filter(filter: Option<&str>, name: &str) -> bool {
    filter.is_none_or(|filter| name.contains(filter))
}

#[derive(Debug, Default, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(default)]
struct TestFile {
    /// Whether the file is compiled with `operand_limits`, and run with `LIMITS`. Like a
    /// `solution`, this is set by hand in the snapshot.
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    operand_limits: bool,

    /// Whether the file is compiled with `hard_fork_2`, and run as it would be after hard fork 2.
    /// Like a `solution`, this is set by hand in the snapshot.
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    hard_fork_2: bool,

    #[serde(flatten)]
    main: TestCase,

    #[serde(skip_serializing_if = "Vec::is_empty")]
    tests: Vec<TestCase>,

    #[serde(skip_serializing_if = "Vec::is_empty")]
    diagnostics: Vec<String>,

    #[serde(skip_serializing_if = "BTreeMap::is_empty")]
    puzzle_hashes: BTreeMap<String, String>,
}

/// The `tests/variants/corpus.yaml` manifest (roadmap 0.6): one entry per puzzle variant.
#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
struct CorpusManifest {
    variants: Vec<VariantEntry>,
}

/// One entry of the variants corpus: a `<name>.rue` file next to the manifest, which is a
/// one-line edit of the `base` puzzle.
#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
struct VariantEntry {
    /// The variant's file stem.
    name: String,
    /// The base puzzle as a path without extension from the repo root, such as
    /// `examples/puzzles/cat`, whose `.yaml` snapshot the variant is compared against.
    base: String,
    /// `broken` or `harmless`.
    kind: String,
    /// What the edit does, in one sentence.
    reason: String,
    /// The check of a later phase that must refuse a broken variant, such as `attack`.
    #[serde(default)]
    check: Option<String>,
    /// A case that the base puzzle refuses (`clvm_error`) and the variant now accepts (an
    /// `output`), which demonstrates the bug at run time.
    #[serde(default)]
    proof: Option<String>,
    /// Text that a diagnostic of the variant contains and no diagnostic of the base puzzle
    /// contains: demonstrates that the named check flags the variant and not the base.
    #[serde(default)]
    diagnostic: Option<String>,
    /// How `rue attack` refuses a variant whose check is `attack`.
    #[serde(default)]
    attack: Option<AttackEntry>,
}

/// How `rue attack` refuses a variant: what `crates/rue-cli/tests/attack.rs` runs. Here it's only
/// checked to be well formed, since this runner doesn't search.
#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
struct AttackEntry {
    /// The property that the variant breaks, and the base puzzle and its harmless variants
    /// don't: a built-in one, or one from `file`.
    property: String,
    /// A file of properties and examples, relative to the variants directory.
    #[serde(default)]
    file: Option<String>,
    /// How many of the first parameters are curried, where the puzzle doesn't mark them.
    #[serde(default)]
    curried: Option<usize>,
}

#[derive(Debug, Default, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(default)]
struct TestCase {
    #[serde(skip_serializing_if = "Option::is_none")]
    name: Option<String>,

    #[serde(skip_serializing_if = "Option::is_none")]
    program: Option<String>,

    #[serde(skip_serializing_if = "Option::is_none")]
    debug_program: Option<String>,

    #[serde(skip_serializing_if = "Option::is_none")]
    solution: Option<String>,

    #[serde(skip_serializing_if = "Option::is_none")]
    output: Option<String>,

    #[serde(skip_serializing_if = "Option::is_none")]
    debug_output: Option<String>,

    #[serde(skip_serializing_if = "Option::is_none")]
    runtime_cost: Option<u64>,

    #[serde(skip_serializing_if = "Option::is_none")]
    byte_cost: Option<u64>,

    #[serde(skip_serializing_if = "Option::is_none")]
    total_cost: Option<u64>,

    #[serde(skip_serializing_if = "Option::is_none")]
    clvm_error: Option<String>,

    #[serde(skip_serializing_if = "Option::is_none")]
    debug_clvm_error: Option<String>,

    #[serde(skip_serializing_if = "Vec::is_empty")]
    print_messages: Vec<String>,
}

fn main() -> Result<()> {
    env_logger::init();

    let args = match parse_args(env::args().skip(1)) {
        Ok(args) => args,
        Err(error) => {
            eprintln!("error: {error}\n\n{USAGE}");
            process::exit(2);
        }
    };

    if args.help {
        println!("{USAGE}");
        return Ok(());
    }

    if args.time {
        let (_total, jobs) = run_timed(Path::new("."), args.filter.as_deref())?;
        // A run that timed nothing (an empty examples/) would pass any budget
        if args.filter.is_none() && jobs == 0 {
            eprintln!("error: no examples found under examples/ to time");
            process::exit(1);
        }
        return Ok(());
    }

    let failed = run_tests(args.filter.as_deref(), Path::new("."), args.bless)?;

    if failed {
        if args.bless {
            eprintln!(
                "\nUpdated the files that differed. Run again without --bless to check them; \
                 anything that still fails, such as a syntax error no snapshot expects, \
                 needs fixing by hand"
            );
        } else {
            eprintln!(
                "\nSome checks failed. If the changes are intended, update the files with \
                 `cargo run -p rue-tests --release -- --bless`"
            );
        }
        process::exit(1);
    }

    Ok(())
}

/// The edit-to-diagnostics loop, timed (roadmap 0.7): compiles each example, each file in `speed/`
/// (if that directory exists) and the standard library once, without generating code, running
/// tests or comparing snapshots, and prints each one's wall-clock time plus `total_seconds: ...`,
/// which the CI speed job compares against the same command run on main. Each example gets its
/// own compiler, so each pays for compiling the standard library, like a `rue check` of one file
/// does. Returns the total seconds and how many files were timed.
fn run_timed(base_path: &Path, filter_arg: Option<&str>) -> Result<(f64, usize)> {
    let total_start = Instant::now();

    let mut jobs = Vec::new();
    collect_test_files(&base_path.join("examples"), filter_arg, &mut jobs)?;
    let speed = base_path.join("speed");
    if speed.try_exists()? {
        collect_test_files(&speed, filter_arg, &mut jobs)?;
    }
    jobs.sort_by(|a, b| a.name.cmp(&b.name));

    for job in &jobs {
        let parent = job.path.parent().unwrap();
        let yaml_file = parent.join(format!("{}.yaml", job.name));
        let file: TestFile = if yaml_file.try_exists()? {
            read_snapshot(&yaml_file)?
        } else {
            TestFile::default()
        };

        let options = CompilerOptions {
            operand_limits: file.operand_limits,
            hard_fork_2: file.hard_fork_2,
            ..CompilerOptions::default()
        };
        options.check_target()?;

        let start = Instant::now();
        let mut ctx = Compiler::new(options);
        if job.is_dir {
            FileTree::compile_path(&mut ctx, &parent.join(&job.name), &mut HashMap::new())?;
        } else {
            FileTree::compile_file(&mut ctx, &parent.join(format!("{}.rue", job.name)))?;
        }
        let diagnostics = ctx.take_diagnostics();
        let seconds = start.elapsed().as_secs_f64();
        println!(
            "time {}: {seconds:.3}s ({} diagnostics)",
            job.name,
            diagnostics.len()
        );
    }

    // The standard library on its own
    let start = Instant::now();
    let _ctx = Compiler::new(CompilerOptions::default());
    let seconds = start.elapsed().as_secs_f64();
    println!("time std: {seconds:.3}s");

    let total = total_start.elapsed().as_secs_f64();
    println!("total_seconds: {total:.3}");

    Ok((total, jobs.len()))
}

fn run_tests(filter_arg: Option<&str>, base_path: &Path, update: bool) -> Result<bool> {
    let mut failed = false;

    let unparsed = check_formatting_corpus(base_path, filter_arg, update, &mut failed)?;
    let mut jobs = Vec::new();
    collect_test_files(&base_path.join("tests"), filter_arg, &mut jobs)?;
    collect_test_files(&base_path.join("examples"), filter_arg, &mut jobs)?;
    run_test_files(&jobs, update, &mut failed)?;
    check_variants_corpus(base_path, filter_arg, &mut failed)?;
    check_expected_parse_errors(&unparsed, filter_arg, &mut failed)?;

    println!("Running std tests");

    let yaml_file = base_path.join("std_tests.yaml");

    let mut file: TestFile = if yaml_file.try_exists()? {
        read_snapshot(&yaml_file)?
    } else {
        TestFile::default()
    };

    let mut allocator = Allocator::new();

    let (mut ctx, mut debug_ctx) = compilers(&file)?;
    let target = ctx.target();

    let unit = FileTree::empty(&mut ctx)?;
    let debug_unit = FileTree::empty(&mut debug_ctx)?;

    file.diagnostics = Vec::new();

    let mut codegen = true;

    for diagnostic in ctx.take_diagnostics() {
        file.diagnostics.push(diagnostic.full_message(base_path));

        if diagnostic.severity == DiagnosticSeverity::Error {
            codegen = false;
        }
    }

    let tests = codegen
        .then(|| unit.tests(&mut ctx, &mut allocator, None, None, base_path, true))
        .transpose()?
        .unwrap_or_default();
    let debug_tests = codegen
        .then(|| debug_unit.tests(&mut debug_ctx, &mut allocator, None, None, base_path, true))
        .transpose()?
        .unwrap_or_default();

    handle_tests(
        &mut allocator,
        target,
        &mut file.tests,
        &tests,
        &debug_tests,
    )?;

    let mut log = String::new();
    compare_snapshot(&yaml_file, &file, update, &mut failed, &mut log)?;
    eprint!("{log}");

    Ok(failed)
}

/// Checks the puzzle-variant corpus in `tests/variants` against its `corpus.yaml` manifest (roadmap
/// 0.6): every variant file has an entry and vice versa; a harmless variant produces the base
/// puzzle's exact program and diagnostics (up to source locations); a marker variant (an annotation
/// such as `#[curried]`) produces the base's exact program, with diagnostics free to differ; a broken
/// variant's `proof` case is
/// refused by the base (`clvm_error`) and accepted by the variant (it has an `output`), which
/// shows the planted bug at run time. The `check` a broken variant names (such as `attack`) is
/// recorded for the later phase that runs it, and asserted once that check exists.
fn check_variants_corpus(
    base_path: &Path,
    filter_arg: Option<&str>,
    failed: &mut bool,
) -> Result<()> {
    let dir = base_path.join("tests").join("variants");
    let manifest_path = dir.join("corpus.yaml");

    if !manifest_path.try_exists()? {
        return Ok(());
    }

    let manifest: CorpusManifest = serde_saphyr::from_str(&fs::read_to_string(&manifest_path)?)
        .with_context(|| format!("couldn't parse {}", manifest_path.display()))?;

    let mut log = String::new();
    writeln!(log, "Running variants corpus")?;
    let mut problems = Vec::new();

    let mut entries: HashMap<&str, &VariantEntry> = HashMap::new();
    for entry in &manifest.variants {
        if entries.insert(entry.name.as_str(), entry).is_some() {
            problems.push(format!("{}: duplicate manifest entry", entry.name));
        }
    }

    // Every variant file has an entry, and every entry a file (with no filter, which names jobs
    // individually)
    let mut files = HashSet::new();
    for entry in fs::read_dir(&dir)? {
        let path = entry?.path();
        if path.extension().is_some_and(|extension| extension == "rue") {
            files.insert(path.file_stem().unwrap().to_string_lossy().to_string());
        }
    }
    if filter_arg.is_none() {
        let entry_names: HashSet<&str> = entries.keys().copied().collect();
        let file_names: HashSet<&str> = files.iter().map(String::as_str).collect();
        for name in files
            .iter()
            .filter(|name| !entry_names.contains(name.as_str()))
        {
            problems.push(format!("{name}: variant file without a manifest entry"));
        }
        for name in entry_names
            .iter()
            .filter(|name| !file_names.contains(**name))
        {
            problems.push(format!("{name}: manifest entry without a variant file"));
        }
    }

    for entry in manifest
        .variants
        .iter()
        .filter(|entry| matches_filter(filter_arg, &entry.name))
    {
        check_variant(base_path, &dir, entry, &mut problems)?;
    }

    for problem in &problems {
        writeln!(log, "  {problem}")?;
    }

    print_log(&log);

    if !problems.is_empty() {
        *failed = true;
    }

    Ok(())
}

/// The diagnostics with their source locations stripped, sorted: a harmless variant's file and
/// line numbers differ from the base's, but the messages must be the same.
fn normalize_diagnostics(diagnostics: &[String]) -> Vec<String> {
    let mut normalized: Vec<String> = diagnostics
        .iter()
        .map(|diagnostic| {
            // Strip every ` at <file>:<line>:<column>`: the primary location follows the
            // message, and a note can carry a location of its own, which names the variant's
            // file. A harmless variant's file and line numbers differ from the base's, but
            // the messages must be the same.
            let mut result = diagnostic.clone();
            loop {
                let mut stripped = None;
                for (index, _) in result.match_indices(" at ") {
                    let after = &result[index + 4..];
                    let (head, rest) = match after.find('\n') {
                        Some(newline) => (&after[..newline], &after[newline..]),
                        None => (after, ""),
                    };
                    let mut parts = head.rsplitn(3, ':');
                    let column = parts.next();
                    let line = parts.next();
                    if let (Some(column), Some(line), Some(_)) = (column, line, parts.next())
                        && !column.is_empty()
                        && column.chars().all(|c| c.is_ascii_digit())
                        && !line.is_empty()
                        && line.chars().all(|c| c.is_ascii_digit())
                    {
                        stripped = Some(format!("{}{}", &result[..index], rest));
                        break;
                    }
                }
                match stripped {
                    Some(next) => result = next,
                    None => break,
                }
            }
            result
        })
        .collect();
    normalized.sort();
    normalized
}

/// Checks one entry of the variants corpus, recording problems for [`check_variants_corpus`].
fn check_variant(
    base_path: &Path,
    dir: &Path,
    entry: &VariantEntry,
    problems: &mut Vec<String>,
) -> Result<()> {
    let mut fail = |message: String| problems.push(format!("{}: {message}", entry.name));

    if entry.reason.is_empty() {
        fail("the reason is empty".to_string());
    }

    let variant_yaml = dir.join(format!("{}.yaml", entry.name));
    let base_yaml = base_path.join(format!("{}.yaml", entry.base));

    // A missing snapshot is a problem of its own (the job that writes it may not have run), not a
    // hard error
    if !variant_yaml.try_exists()? {
        fail("the variant's snapshot is missing (run with --bless)".to_string());
        return Ok(());
    }
    if !base_yaml.try_exists()? {
        fail("the base puzzle's snapshot is missing".to_string());
        return Ok(());
    }

    match entry.kind.as_str() {
        "harmless" => {
            if entry.check.is_some()
                || entry.proof.is_some()
                || entry.diagnostic.is_some()
                || entry.attack.is_some()
            {
                fail("a harmless variant has no check, proof, diagnostic or attack".to_string());
            }

            let variant = read_snapshot(&variant_yaml)?;
            let base = read_snapshot(&base_yaml)?;

            // A harmless edit changes nothing observable: the program is the base's, and so are
            // the diagnostics, up to the source location, which names the variant's own file and
            // lines. (The base puzzle may itself have diagnostics — a lint that flags it flags
            // its harmless variants too.)
            if normalize_diagnostics(&variant.diagnostics)
                != normalize_diagnostics(&base.diagnostics)
            {
                fail(format!(
                    "a harmless variant's diagnostics differ from the base puzzle's: {:?} vs {:?}",
                    variant.diagnostics, base.diagnostics
                ));
            }

            if variant.main.program.is_none() {
                fail("a harmless variant doesn't compile".to_string());
            } else if variant.main.program != base.main.program {
                fail("a harmless variant's program differs from the base puzzle's".to_string());
            }
        }
        "marker" => {
            // An annotation variant, such as one marking parameters `#[curried]`: the marker
            // never changes the compiled program, but it can change diagnostics — that is its
            // purpose — so only the program is compared.
            if entry.check.is_some()
                || entry.proof.is_some()
                || entry.diagnostic.is_some()
                || entry.attack.is_some()
            {
                fail("a marker variant has no check, proof, diagnostic or attack".to_string());
            }

            let variant = read_snapshot(&variant_yaml)?;
            let base = read_snapshot(&base_yaml)?;

            if variant.main.program.is_none() {
                fail("a marker variant doesn't compile".to_string());
            } else if variant.main.program != base.main.program {
                fail("a marker variant's program differs from the base puzzle's".to_string());
            }
        }
        "broken" => {
            if entry.check.as_deref().is_none_or(str::is_empty) {
                fail("a broken variant names the check that must refuse it".to_string());
            }

            // An edit that leaves the program alone, such as one to a test helper, or that stops it
            // compiling, gives the check nothing to refuse
            let variant = read_snapshot(&variant_yaml)?;
            let base = read_snapshot(&base_yaml)?;

            if variant.main.program.is_none() {
                fail("a broken variant still compiles, but has no program".to_string());
            } else if variant.main.program == base.main.program {
                fail("a broken variant's program is the same as the base puzzle's".to_string());
            }

            // How `rue attack` refuses the variant is run by the CLI's tests, which search. Here
            // it only has to make sense: it's for the `attack` check, it names a property, and
            // its file exists.
            if let Some(attack) = &entry.attack {
                if entry.check.as_deref() != Some("attack") {
                    fail(
                        "only a variant whose check is `attack` says how it's attacked".to_string(),
                    );
                }
                if attack.property.is_empty() {
                    fail("the property that the attack breaks is empty".to_string());
                }
                if attack.curried == Some(0) {
                    fail("`curried: 0` says nothing: leave it out".to_string());
                }
                if let Some(file) = &attack.file
                    && !dir.join(file).try_exists()?
                {
                    fail(format!("the attack's file `{file}` doesn't exist"));
                }
            }

            // The named check must flag the variant and not the base: some diagnostic of the
            // variant contains the text, and none of the base's does.
            if let Some(diagnostic) = &entry.diagnostic {
                if diagnostic.is_empty() {
                    fail("the diagnostic text is empty".to_string());
                } else {
                    if !variant
                        .diagnostics
                        .iter()
                        .any(|d| d.contains(diagnostic.as_str()))
                    {
                        fail(format!(
                            "no diagnostic of the variant contains `{diagnostic}`"
                        ));
                    }
                    if base
                        .diagnostics
                        .iter()
                        .any(|d| d.contains(diagnostic.as_str()))
                    {
                        fail(format!(
                            "a diagnostic of the base puzzle contains `{diagnostic}`"
                        ));
                    }
                }
            }

            if let Some(proof) = &entry.proof {
                fn case<'a>(file: &'a TestFile, proof: &str) -> Option<&'a TestCase> {
                    std::iter::once(&file.main)
                        .chain(&file.tests)
                        .find(|case| case.name.as_deref() == Some(proof))
                }

                let base_file = read_snapshot(&base_yaml)?;
                let variant_file = read_snapshot(&variant_yaml)?;

                let Some(base_case) = case(&base_file, proof) else {
                    fail(format!("the base puzzle has no case `{proof}`"));
                    return Ok(());
                };
                if base_case.clvm_error.is_none() {
                    fail(format!(
                        "proof case `{proof}` isn't refused by the base puzzle (no clvm_error)"
                    ));
                }

                match case(&variant_file, proof) {
                    Some(case)
                        if case.output.is_some()
                            && case.clvm_error.is_none()
                            && case.debug_clvm_error.is_none() => {}
                    Some(case) => fail(format!(
                        "proof case `{proof}` isn't accepted by the variant: output={:?} clvm_error={:?}",
                        case.output, case.clvm_error
                    )),
                    None => fail(format!("the variant has no case `{proof}`")),
                }
            }
        }
        kind => fail(format!(
            "unknown kind `{kind}`, expected `broken`, `harmless` or `marker`"
        )),
    }

    Ok(())
}

/// Checks that each `.rue` file is formatted, and with `update`, reformats it. Returns the files
/// the formatter couldn't parse, with the parser's diagnostics, for
/// [`check_expected_parse_errors`] to check against their snapshots.
fn check_formatting_corpus(
    base_path: &Path,
    filter_arg: Option<&str>,
    update: bool,
    failed: &mut bool,
) -> Result<Vec<(PathBuf, Vec<Diagnostic>)>> {
    println!("Checking Rue formatting");
    let mut files = Vec::new();
    collect_rue_files(&base_path.join("tests"), &mut files)?;
    collect_rue_files(&base_path.join("examples"), &mut files)?;
    collect_rue_files(&base_path.join("crates/rue-compiler/src/std"), &mut files)?;
    files.sort();

    let mut unparsed = Vec::new();

    for path in files {
        let display = path.strip_prefix(base_path).unwrap_or(&path);
        if !matches_filter(filter_arg, &display.to_string_lossy()) {
            continue;
        }

        let original = fs::read_to_string(&path)?;
        let formatted = match format_source(&original, &FormatOptions::default()) {
            Ok(formatted) => formatted,
            Err(FormatError::Parse { diagnostics }) => {
                unparsed.push((path, diagnostics));
                continue;
            }
            Err(error) => {
                eprintln!("Formatter failed for {}: {error}", display.display());
                *failed = true;
                continue;
            }
        };

        if formatted == original {
            continue;
        }

        *failed = true;
        if update {
            fs::write(&path, formatted)?;
            eprintln!("Formatting differed, updated {}", display.display());
        } else {
            eprintln!("Formatting differs for {}", display.display());
        }
    }

    Ok(unparsed)
}

/// The formatter can't format a file with syntax errors, which some tests contain on purpose.
/// A file is only skipped if it has a snapshot next to it (`<name>.yaml`) that records each of
/// the syntax errors, so a file that stops parsing by mistake is still reported.
///
/// Errors are matched by message and file, not position: the formatter adds a final newline
/// before parsing, so an error at the end of a file without one is reported a line later than
/// the compiler reports it.
///
/// The formatting pass filters by path but tests are filtered by name, so a file whose test
/// didn't run under the filter isn't checked, since its snapshot may not have been written yet.
fn check_expected_parse_errors(
    unparsed: &[(PathBuf, Vec<Diagnostic>)],
    filter_arg: Option<&str>,
    failed: &mut bool,
) -> Result<()> {
    for (path, diagnostics) in unparsed {
        let display = short_path(path).display();
        let yaml_file = path.with_extension("yaml");
        if !matches_filter(filter_arg, &test_name(path)?) {
            println!("Skipped formatting {display}, since its test doesn't match the filter");
            continue;
        }

        let expected = if yaml_file.try_exists()? {
            read_snapshot(&yaml_file)?.diagnostics
        } else {
            Vec::new()
        };

        let file_name = path.file_name().unwrap_or_default().to_string_lossy();
        let unexpected: Vec<String> = diagnostics
            .iter()
            .filter_map(|diagnostic| {
                let prefix = format!("{} at {file_name}:", diagnostic.kind);
                (!expected.iter().any(|message| message.starts_with(&prefix)))
                    .then(|| format!("{prefix}{}", diagnostic.start()))
            })
            .collect();

        if unexpected.is_empty() {
            println!("Skipped formatting {display}, since its snapshot expects its syntax errors");
            continue;
        }

        *failed = true;
        eprintln!(
            "Formatter could not parse {display}, and these syntax errors aren't in {}:",
            short_path(&yaml_file).display()
        );
        for message in unexpected {
            eprintln!("  {message}");
        }
    }

    Ok(())
}

/// The name `collect_test_files` filters the test that compiles a `.rue` file by: the name of the nearest
/// directory test (a `<name>/` directory next to `<name>.yaml` and no `<name>.rue`) that contains
/// the file, or else the file's own name.
fn test_name(path: &Path) -> Result<String> {
    for directory in path.ancestors().skip(1) {
        if directory.with_extension("yaml").try_exists()?
            && !directory.with_extension("rue").try_exists()?
            && let Some(name) = directory.file_name()
        {
            return Ok(name.to_string_lossy().to_string());
        }
    }
    Ok(path
        .file_stem()
        .unwrap_or_default()
        .to_string_lossy()
        .to_string())
}

fn collect_rue_files(path: &Path, files: &mut Vec<std::path::PathBuf>) -> Result<()> {
    for entry in fs::read_dir(path)? {
        let entry = entry?;
        let path = entry.path();
        if path.is_dir() {
            collect_rue_files(&path, files)?;
        } else if path.extension().is_some_and(|extension| extension == "rue") {
            files.push(path);
        }
    }
    Ok(())
}

/// A snapshot test that `collect_test_files` found: its name, its `.rue` file or `.yaml`
/// snapshot, and whether it's a directory test.
#[derive(Debug, Clone)]
struct TestJob {
    name: String,
    path: PathBuf,
    is_dir: bool,
}

/// Checks the snapshot tests under `path`.
#[cfg(test)]
fn walk_dir(path: &Path, filter_arg: Option<&str>, update: bool, failed: &mut bool) -> Result<()> {
    let mut jobs = Vec::new();
    collect_test_files(path, filter_arg, &mut jobs)?;
    run_test_files(&jobs, update, failed)
}

fn collect_test_files(
    path: &Path,
    filter_arg: Option<&str>,
    jobs: &mut Vec<TestJob>,
) -> Result<()> {
    let mut directories = IndexMap::new();
    let mut directories_to_exclude = HashSet::new();

    for entry in fs::read_dir(path)? {
        let entry = entry?;
        let path = entry.path();

        if path.is_dir() {
            directories.insert(entry.file_name().to_string_lossy().to_string(), path);
            continue;
        }

        let file_name = entry.file_name();
        let file_name = file_name.to_str().unwrap();

        if let Some(name) = file_name.strip_suffix(".rue") {
            if matches_filter(filter_arg, name) && !path.with_extension("yaml").try_exists()? {
                jobs.push(TestJob {
                    name: name.to_string(),
                    path,
                    is_dir: false,
                });
            }
            continue;
        }

        let Some(name) = file_name.strip_suffix(".yaml") else {
            continue;
        };

        // The variants corpus manifest drives `check_variants_corpus`, it isn't a snapshot test
        if name == "corpus"
            && path
                .parent()
                .and_then(Path::file_name)
                .is_some_and(|dir| dir == "variants")
        {
            continue;
        }

        // The equiv allow-list isn't a snapshot test. Skip only the exact
        // tests/equiv/allow.yaml file, not every .yaml in every equiv directory.
        if name == "allow"
            && path
                .parent()
                .and_then(Path::file_name)
                .is_some_and(|dir| dir == "equiv")
            && path
                .parent()
                .and_then(Path::parent)
                .and_then(Path::file_name)
                .is_some_and(|dir| dir == "tests")
        {
            continue;
        }

        let mut is_dir = false;

        if !entry
            .path()
            .parent()
            .unwrap()
            .join(format!("{name}.rue"))
            .try_exists()?
        {
            directories_to_exclude.insert(name.to_string());
            is_dir = true;
        }

        if !matches_filter(filter_arg, name) {
            continue;
        }

        jobs.push(TestJob {
            name: name.to_string(),
            path: entry.path(),
            is_dir,
        });
    }

    for (name, path) in directories {
        if directories_to_exclude.contains(&name) {
            continue;
        }
        collect_test_files(&path, filter_arg, jobs)?;
    }

    Ok(())
}

/// The slowest snapshot tests, slowest first. They're started before the others, since the
/// slowest takes about as long as all of the others together on four cores, and the run would
/// otherwise wait for whichever of them started last. A test missing from this list only makes
/// the run slower.
const SLOW_TESTS: &[&str] = &[
    "nested_generic_function_cycles",
    "imprecise_narrowing",
    "prefarm_inner",
    "dao_lockup",
    "dao_proposal",
    "dao_spend_p2_singleton_v2",
];

/// Runs the snapshot tests on a thread for each core, the ones in [`SLOW_TESTS`] first. Each
/// test's output is buffered and printed in one piece when it finishes, so the reports of tests
/// that run at the same time don't interleave.
fn run_test_files(jobs: &[TestJob], update: bool, failed: &mut bool) -> Result<()> {
    let mut jobs: Vec<&TestJob> = jobs.iter().collect();
    jobs.sort_by_key(|job| {
        SLOW_TESTS
            .iter()
            .position(|name| *name == job.name)
            .unwrap_or(SLOW_TESTS.len())
    });
    let jobs = jobs.as_slice();

    let threads = thread::available_parallelism().map_or(1, NonZeroUsize::get);
    let next = AtomicUsize::new(0);
    let any_failed = AtomicBool::new(false);

    thread::scope(|scope| {
        let handles: Vec<_> = (0..threads.min(jobs.len()))
            .map(|_| {
                thread::Builder::new()
                    // Some of the stress tests nest deeply
                    .stack_size(64 * 1024 * 1024)
                    .spawn_scoped(scope, || -> Result<()> {
                        loop {
                            let index = next.fetch_add(1, Ordering::Relaxed);
                            let Some(job) = jobs.get(index) else {
                                return Ok(());
                            };
                            let mut log = String::new();
                            let mut job_failed = false;
                            let result = handle_test_file(
                                &job.name,
                                &job.path,
                                &mut job_failed,
                                update,
                                job.is_dir,
                                &mut log,
                            );
                            print_log(&log);
                            if job_failed {
                                any_failed.store(true, Ordering::Relaxed);
                            }
                            if let Err(error) = result {
                                // The other threads stop after the test they're on
                                next.store(jobs.len(), Ordering::Relaxed);
                                return Err(
                                    error.context(format!("couldn't run {}", job.path.display()))
                                );
                            }
                        }
                    })
                    .expect("couldn't spawn a test thread")
            })
            .collect();

        handles.into_iter().try_for_each(|handle| {
            handle
                .join()
                .unwrap_or_else(|panic| std::panic::resume_unwind(panic))
        })
    })?;

    if any_failed.load(Ordering::Relaxed) {
        *failed = true;
    }

    Ok(())
}

/// Prints a test's buffered output: its progress line to stdout and its failures to stderr.
fn print_log(log: &str) {
    let (progress, failures) = log.split_once('\n').unwrap_or((log, ""));
    println!("{progress}");
    if !failures.is_empty() {
        let mut stderr = std::io::stderr().lock();
        let _ = stderr.write_all(failures.as_bytes());
    }
}

fn handle_test_file(
    name: &str,
    entry: &Path,
    failed: &mut bool,
    update: bool,
    is_dir: bool,
    log: &mut String,
) -> Result<()> {
    let parent = entry.parent().unwrap();
    let yaml_file = parent.join(format!("{name}.yaml"));

    writeln!(log, "Running {name}")?;

    let mut file: TestFile = if yaml_file.try_exists()? {
        read_snapshot(&yaml_file)?
    } else {
        TestFile::default()
    };

    let mut allocator = Allocator::new();

    let (mut ctx, mut debug_ctx) = compilers(&file)?;
    let target = ctx.target();

    let (unit, debug_unit, kind, base_path) = if is_dir {
        let rue_dir = parent.join(name);
        let unit = FileTree::compile_path(&mut ctx, &rue_dir, &mut HashMap::new())?;
        let debug_unit = FileTree::compile_path(&mut debug_ctx, &rue_dir, &mut HashMap::new())?;
        let main_file = rue_dir.join("main.rue");
        let kind = main_file
            .try_exists()?
            .then(|| normalize_path(&main_file))
            .transpose()?;
        (unit, debug_unit, kind, rue_dir.canonicalize()?)
    } else {
        let rue_file = parent.join(format!("{name}.rue"));
        let unit = FileTree::compile_file(&mut ctx, &rue_file)?;
        let debug_unit = FileTree::compile_file(&mut debug_ctx, &rue_file)?;
        let kind = Some(normalize_path(&rue_file)?);
        (unit, debug_unit, kind, parent.canonicalize()?)
    };

    file.diagnostics = Vec::new();

    let mut codegen = true;

    for diagnostic in ctx.take_diagnostics() {
        file.diagnostics.push(diagnostic.full_message(&base_path));

        if diagnostic.severity == DiagnosticSeverity::Error {
            codegen = false;
        }
    }

    // Every placeholder for code that couldn't be compiled must be covered by an error, which is
    // also checked before generating code, but not every test generates code
    if codegen {
        for ctx in [&ctx, &debug_ctx] {
            assert_eq!(
                ctx.first_placeholder(),
                None,
                "a placeholder was made without an error"
            );
        }
    }

    let main = kind
        .as_ref()
        .filter(|_| codegen)
        .map(|kind| unit.main(&mut ctx, &mut allocator, kind, base_path.clone()));
    let debug_main = kind
        .as_ref()
        .filter(|_| codegen)
        .map(|kind| debug_unit.main(&mut debug_ctx, &mut allocator, kind, base_path.clone()));
    let (main, debug_main) = main_programs(main, debug_main, &mut file.diagnostics)?;

    if let Some(kind) = &kind {
        for (ctx, unit, program) in [
            (&mut ctx, &unit, main),
            (&mut debug_ctx, &debug_unit, debug_main),
        ] {
            if let Some(program) = program {
                check_debug_metadata(ctx, unit, &mut allocator, kind, &base_path, program)?;
            }
        }
    }

    let tests = codegen
        .then(|| unit.tests(&mut ctx, &mut allocator, None, None, &base_path, false))
        .transpose()?
        .unwrap_or_default();
    let debug_tests = codegen
        .then(|| {
            debug_unit.tests(
                &mut debug_ctx,
                &mut allocator,
                None,
                None,
                &base_path,
                false,
            )
        })
        .transpose()?
        .unwrap_or_default();

    handle_test_case(&mut allocator, target, &mut file.main, main, debug_main)?;

    // Phase 2.1: compare debug and release builds on generated solutions
    if codegen && !update {
        check_equiv(
            name,
            &mut ctx,
            &mut debug_ctx,
            &unit,
            &debug_unit,
            kind.as_ref(),
            &base_path,
            &mut allocator,
            main,
            debug_main,
            failed,
            log,
        )?;
    }

    file.puzzle_hashes = BTreeMap::new();

    if is_dir && codegen {
        for source in unit.all_files() {
            let SourceKind::File(path) = &source.source.kind else {
                continue;
            };

            if kind.as_ref() == Some(&source.source.kind) {
                continue;
            }

            let Some(ptr) = unit.main(
                &mut ctx,
                &mut allocator,
                &source.source.kind,
                base_path.clone(),
            )?
            else {
                continue;
            };

            let name = Path::new(path)
                .strip_prefix(&base_path)
                .unwrap_or(Path::new(path))
                .to_string_lossy()
                .to_string();

            file.puzzle_hashes
                .insert(name, tree_hash(&allocator, ptr).to_string());
        }
    }

    handle_tests(
        &mut allocator,
        target,
        &mut file.tests,
        &tests,
        &debug_tests,
    )?;

    compare_snapshot(&yaml_file, &file, update, failed, log)?;

    Ok(())
}

/// Checks that compiling `main` along with a debug metadata sidecar doesn't change the program.
fn check_debug_metadata(
    ctx: &mut Compiler,
    unit: &FileTree,
    allocator: &mut Allocator,
    kind: &SourceKind,
    base_path: &Path,
    program: NodePtr,
) -> Result<()> {
    let (with_metadata, _) = unit
        .main_with_debug_metadata(ctx, allocator, kind, base_path.to_path_buf())?
        .context("main has a program, so it has one with a sidecar")?;

    anyhow::ensure!(
        node_to_bytes(allocator, with_metadata)? == node_to_bytes(allocator, program)?,
        "compiling main with a debug metadata sidecar changed the program"
    );

    Ok(())
}

/// The programs for `main` and its debug build. Generated code that's nested too deeply is an
/// error that's only found once code is generated, so it's recorded with the diagnostics (the
/// debug build's too, if its message differs), and then neither build has a program.
fn main_programs(
    main: Option<Result<Option<NodePtr>, Error>>,
    debug_main: Option<Result<Option<NodePtr>, Error>>,
    diagnostics: &mut Vec<String>,
) -> Result<(Option<NodePtr>, Option<NodePtr>)> {
    let mut programs = [None, None];
    let mut too_deep = false;

    for (program, result) in programs.iter_mut().zip([main, debug_main]) {
        match result.transpose() {
            Ok(ptr) => *program = ptr.flatten(),
            Err(Error::LoweringTooDeep { message, .. }) => {
                too_deep = true;

                if !diagnostics.contains(&message) {
                    diagnostics.push(message);
                }
            }
            Err(error) => return Err(error.into()),
        }
    }

    let [main, debug_main] = if too_deep { [None, None] } else { programs };

    Ok((main, debug_main))
}

/// Phase 2.1: compares the debug and release builds of `main` and each export with parameters
/// on generated solutions. A difference that isn't documented fails the test. Runs that
/// compared nothing, and entrypoints that accepted no typed solution, are logged and don't.
///
/// Known limits:
/// - Only entrypoints with a parameter that isn't curried are compared, and in a directory
///   test only those of `main.rue`. The other files are skipped without a message.
/// - The seed is always 0, so every run makes the same solutions.
/// - The allow-list is keyed by test name and entrypoint, not by path: tests of the same name
///   in two directories share an entry. An entry allows every difference of its entrypoint.
/// - The check is skipped with `--bless`, which has nothing of it to update.
#[allow(clippy::too_many_arguments)]
fn check_equiv(
    test_name: &str,
    ctx: &mut Compiler,
    debug_ctx: &mut Compiler,
    unit: &FileTree,
    debug_unit: &FileTree,
    kind: Option<&SourceKind>,
    base_path: &Path,
    allocator: &mut Allocator,
    main: Option<NodePtr>,
    debug_main: Option<NodePtr>,
    failed: &mut bool,
    log: &mut String,
) -> Result<()> {
    let Some(kind) = kind else {
        return Ok(());
    };

    // Load the allow-list of known differences
    let allowed = load_equiv_allow_list(base_path);

    let flags = ctx.target().flags();
    let mut entrypoints = Vec::new();

    // Find the main symbol
    let Some(tree) = unit.find(kind) else {
        return Ok(());
    };
    let scope = ctx.module(tree.module).scope;

    // Main entrypoint (already compiled by the caller)
    if let (Some(release_ptr), Some(debug_ptr)) = (main, debug_main)
        && let Some(main_symbol) = ctx.scope(scope).symbol("main")
        && let Some(function) = entrypoint_function(ctx, main_symbol)
    {
        let release_bytes = node_to_bytes(allocator, release_ptr)?;
        let debug_bytes = node_to_bytes(allocator, debug_ptr)?;

        if let Some(target) = Target::new(ctx, function, debug_bytes.clone(), flags) {
            let curried = target.curried();
            if target.parameters.len() > curried {
                entrypoints.push(Entrypoint {
                    name: "main".to_string(),
                    reference_program: debug_bytes,
                    other_program: release_bytes,
                    target,
                });
            }
        }
    }

    // Export entrypoints with parameters. Exports aren't compiled by the snapshot runner, so
    // compile them here. A `LoweringTooDeep` error skips the export, as it does for `main`.
    let release_exports = match unit.exports(ctx, allocator, Some(kind), None, base_path) {
        Ok(exports) => exports,
        Err(Error::LoweringTooDeep { .. }) => Vec::new(),
        Err(error) => return Err(error.into()),
    };
    let debug_exports = match debug_unit.exports(debug_ctx, allocator, Some(kind), None, base_path)
    {
        Ok(exports) => exports,
        Err(Error::LoweringTooDeep { .. }) => Vec::new(),
        Err(error) => return Err(error.into()),
    };

    for release_export in &release_exports {
        let Some(debug_export) = debug_exports.iter().find(|e| e.name == release_export.name)
        else {
            continue;
        };

        let Some(function) = entrypoint_function(ctx, release_export.symbol) else {
            continue;
        };

        let release_bytes = node_to_bytes(allocator, release_export.ptr)?;
        let debug_bytes = node_to_bytes(allocator, debug_export.ptr)?;

        if let Some(target) = Target::new(ctx, function, debug_bytes.clone(), flags) {
            let curried = target.curried();
            if target.parameters.len() > curried {
                entrypoints.push(Entrypoint {
                    name: format!("export:{}", release_export.name),
                    reference_program: debug_bytes,
                    other_program: release_bytes,
                    target,
                });
            }
        }
    }

    if entrypoints.is_empty() {
        return Ok(());
    }

    let config = CompareConfig::default();

    let report = compare(&config, &entrypoints)?;

    // Report differences. Each line names the test as well, which is the key of the allow-list
    for ep_report in &report.entrypoints {
        let entrypoint_key = format!("{}:{}", test_name, ep_report.name);
        let different = ep_report.typed.different + ep_report.malformed.different;

        if ep_report.has_unexplained_difference() {
            if allowed.contains(&entrypoint_key) {
                writeln!(
                    log,
                    "  equiv: {entrypoint_key} has {different} known difference(s) (allowed)"
                )?;
            } else {
                *failed = true;
                writeln!(
                    log,
                    "  equiv: {entrypoint_key} has {different} unexplained difference(s)"
                )?;
                for diff in &ep_report.differences {
                    if !diff.curried.is_empty() {
                        writeln!(log, "    curried: {:?}", diff.curried)?;
                    }
                    writeln!(log, "    solution ({:?}): {:?}", diff.kind, diff.solution)?;
                    writeln!(log, "    debug:  {:?}", diff.reference)?;
                    writeln!(log, "    release: {:?}", diff.other)?;
                }
            }
        }

        // Report the runs that compared nothing, which a pass says nothing about. A comparison
        // that stops at the limit on the total cost counts what it left out as one such run
        let runs = ep_report.typed.total() + ep_report.malformed.total();
        let planned = config.typed_runs + config.malformed_runs;
        let inconclusive = ep_report.typed.inconclusive + ep_report.malformed.inconclusive;
        let not_comparable = ep_report.typed.not_comparable + ep_report.malformed.not_comparable;
        if inconclusive > 0 || not_comparable > 0 || runs < planned {
            writeln!(
                log,
                "  equiv: {entrypoint_key} compared nothing on {inconclusive} inconclusive and \
                 {not_comparable} not comparable run(s), of {runs} made and {planned} planned"
            )?;
        }

        // Report entrypoints that never accepted a typed solution
        if ep_report.typed.accepted == 0 && ep_report.typed.total() > 0 {
            writeln!(
                log,
                "  equiv: {entrypoint_key} accepted no typed solution \
                 ({} typed, {} malformed runs)",
                ep_report.typed.total(),
                ep_report.malformed.total()
            )?;
        }
    }

    Ok(())
}

/// Loads the allow-list of known debug/release differences from `tests/equiv/allow.yaml`.
/// Returns a set of `"<test>:<entrypoint>"` keys.
fn load_equiv_allow_list(base_path: &Path) -> HashSet<String> {
    #[derive(Deserialize)]
    struct AllowFile {
        #[serde(default)]
        allow: Vec<AllowEntry>,
    }

    #[derive(Deserialize)]
    struct AllowEntry {
        name: String,
        #[allow(dead_code)]
        reason: String,
    }

    // Walk up from base_path to find the repo root (the directory containing tests/equiv/)
    let mut dir = base_path;
    loop {
        let path = dir.join("tests/equiv/allow.yaml");
        if let Ok(text) = fs::read_to_string(&path) {
            let Ok(parsed) = serde_saphyr::from_str::<AllowFile>(&text) else {
                return HashSet::new();
            };
            return parsed.allow.into_iter().map(|e| e.name).collect();
        }
        let Some(parent) = dir.parent() else {
            return HashSet::new();
        };
        if parent == dir {
            return HashSet::new();
        }
        dir = parent;
    }
}

/// Finds the function that an entrypoint symbol refers to, looking through constants.
fn entrypoint_function(ctx: &Compiler, symbol: SymbolId) -> Option<SymbolId> {
    let mut seen = HashSet::from([symbol]);
    let mut current = symbol;
    loop {
        match ctx.symbol(current) {
            Symbol::Function(_) => return Some(current),
            Symbol::Constant(constant) => {
                let value = ctx.without_casts(constant.value.hir);
                let (Hir::Reference(next) | Hir::Lambda(next)) = ctx.hir(value) else {
                    return None;
                };
                if !seen.insert(*next) {
                    return None;
                }
                current = *next;
            }
            _ => return None,
        }
    }
}

/// The release and debug compilers for a snapshot, with the target it sets by hand.
fn compilers(file: &TestFile) -> Result<(Compiler, Compiler)> {
    let target = |options: CompilerOptions| CompilerOptions {
        operand_limits: file.operand_limits,
        hard_fork_2: file.hard_fork_2,
        ..options
    };
    let options = target(CompilerOptions::default());
    options.check_target()?;

    Ok((
        Compiler::new(options),
        Compiler::new(target(CompilerOptions::debug())),
    ))
}

/// Runs each test and its debug build, and records the results in the snapshot's test cases.
fn handle_tests(
    allocator: &mut Allocator,
    target: ClvmTarget,
    test_cases: &mut Vec<TestCase>,
    tests: &[CompiledTest],
    debug_tests: &[CompiledTest],
) -> Result<()> {
    assert_eq!(debug_tests.len(), tests.len());

    *test_cases = match_test_cases(
        std::mem::take(test_cases),
        tests.iter().map(|test| test.name.clone()),
    );

    for ((test_case, test), debug_test) in test_cases.iter_mut().zip(tests).zip(debug_tests) {
        handle_test_case(
            allocator,
            target,
            test_case,
            Some(test.ptr),
            Some(debug_test.ptr),
        )?;
    }

    Ok(())
}

/// Lines up the test cases of the old snapshot with the compiled tests, by name, so that a
/// `solution` set by hand stays with its test when tests are added, removed or reordered. A test
/// that isn't in the old snapshot gets a default test case.
fn match_test_cases(
    mut old: Vec<TestCase>,
    names: impl IntoIterator<Item = Option<String>>,
) -> Vec<TestCase> {
    names
        .into_iter()
        .map(|name| {
            old.iter()
                .position(|test_case| test_case.name == name)
                .map_or_else(
                    || TestCase {
                        name,
                        ..TestCase::default()
                    },
                    |index| old.remove(index),
                )
        })
        .collect()
}

/// Serializes `value` as snapshot YAML, with each single-line string on one line rather than
/// folded at 80 columns, so long CLVM programs stay greppable and diffs stay line-sized.
fn to_yaml<T: Serialize>(value: &T) -> Result<String> {
    let options = serde_saphyr::ser_options! {
        folded_wrap_chars: usize::MAX,
    };
    Ok(serde_saphyr::to_string_with_options(value, options)?)
}

fn read_snapshot(yaml_file: &Path) -> Result<TestFile> {
    serde_saphyr::from_str(&fs::read_to_string(yaml_file)?)
        .with_context(|| format!("couldn't parse {}", yaml_file.display()))
}

/// Reports how `actual` differs from the snapshot in `yaml_file`, and with `update`, writes
/// `actual` to it. Anything but the exact text `--bless` would write fails, including a missing
/// snapshot or a key the harness doesn't know, so a passing check means `--bless` changes
/// nothing.
fn compare_snapshot(
    yaml_file: &Path,
    actual: &TestFile,
    update: bool,
    failed: &mut bool,
    log: &mut String,
) -> Result<()> {
    let display = short_path(yaml_file).display();
    let text = to_yaml(actual)?;
    let existing = yaml_file
        .try_exists()?
        .then(|| fs::read_to_string(yaml_file))
        .transpose()?;

    if existing.as_deref() == Some(text.as_str()) {
        return Ok(());
    }

    *failed = true;

    let expected = match &existing {
        Some(existing) => serde_saphyr::from_str(existing)?,
        None => Value::Object(Map::new()),
    };
    let mut differences = Vec::new();
    diff_values(
        "",
        Some(&expected),
        Some(&serde_json::to_value(actual)?),
        &mut differences,
    );

    match (existing.is_some(), update) {
        (true, true) => writeln!(log, "Updated {display}:")?,
        (true, false) => writeln!(log, "Snapshot differs for {display}:")?,
        (false, true) => writeln!(log, "Created {display}:")?,
        (false, false) => writeln!(log, "Snapshot {display} is missing:")?,
    }

    if differences.is_empty() {
        writeln!(log, "  (only the YAML formatting differs)")?;
    }

    for difference in differences {
        writeln!(log, "{difference}")?;
    }

    if update {
        fs::write(yaml_file, text)?;
    }

    Ok(())
}

/// The path without a leading `./`, for messages.
fn short_path(path: &Path) -> &Path {
    path.strip_prefix(".").unwrap_or(path)
}

/// Describes each field that differs between two snapshots, by its path in the YAML file
/// (such as `tests[2].output`), with the expected value marked `-` and the actual one `+`.
/// A value that's `None` is absent: a key only on one side, or an index past the end of a list.
fn diff_values(
    path: &str,
    expected: Option<&Value>,
    actual: Option<&Value>,
    differences: &mut Vec<String>,
) {
    if expected == actual {
        return;
    }

    match (expected, actual) {
        (Some(Value::Object(expected)), Some(Value::Object(actual))) => {
            let keys = expected
                .keys()
                .chain(actual.keys().filter(|key| !expected.contains_key(*key)));

            for key in keys {
                let path = if path.is_empty() {
                    key.clone()
                } else {
                    format!("{path}.{key}")
                };
                diff_values(&path, expected.get(key), actual.get(key), differences);
            }
        }
        (Some(Value::Array(expected)), Some(Value::Array(actual))) => {
            for i in 0..expected.len().max(actual.len()) {
                let expected = expected.get(i);
                let actual = actual.get(i);
                let name = actual
                    .or(expected)
                    .and_then(|value| value.get("name"))
                    .and_then(Value::as_str)
                    .map_or_else(String::new, |name| format!(" ({name})"));
                diff_values(&format!("{path}[{i}]{name}"), expected, actual, differences);
            }
        }
        _ => {
            let path = if path.is_empty() { "(root)" } else { path };
            let mut difference = format!("  {path}:");
            for (marker, value) in [('-', expected), ('+', actual)] {
                if let Some(value) = value {
                    for line in format_value(value).lines() {
                        write!(difference, "\n    {marker} {line}").unwrap();
                    }
                }
            }
            differences.push(difference);
        }
    }
}

/// A single-line string as it is, and anything else (including an empty or multi-line string,
/// so its quoting and final newline show) as YAML.
fn format_value(value: &Value) -> String {
    match value {
        Value::String(string) if !string.is_empty() && !string.contains('\n') => string.clone(),
        _ => {
            to_yaml(value).map_or_else(|_| format!("{value:?}"), |yaml| yaml.trim_end().to_string())
        }
    }
}

/// Runs the program and its debug build with the flags of the target they're compiled for, and
/// records the results in the test case.
fn handle_test_case(
    allocator: &mut Allocator,
    target: ClvmTarget,
    test_case: &mut TestCase,
    program: Option<NodePtr>,
    debug_program: Option<NodePtr>,
) -> Result<()> {
    let Some(ptr) = program else {
        test_case.program = None;
        test_case.debug_program = None;
        test_case.output = None;
        test_case.debug_output = None;
        test_case.clvm_error = None;
        test_case.debug_clvm_error = None;
        test_case.runtime_cost = None;
        test_case.byte_cost = None;
        test_case.total_cost = None;

        return Ok(());
    };

    let debug_ptr = debug_program.unwrap();

    let env = assemble_for(
        allocator,
        test_case.solution.as_deref().unwrap_or("()"),
        target.hard_fork_2,
    )?;

    test_case.program = Some(disassemble_program_for(allocator, ptr, target.hard_fork_2));
    test_case.debug_program = Some(disassemble_program_for(
        allocator,
        debug_ptr,
        target.hard_fork_2,
    ));

    let response = run_program(
        allocator,
        &ChiaDialect::new(target.flags()),
        ptr,
        env,
        100_000_000,
    );

    let debug_dialect = DebugDialect::new(target.flags(), false);
    let debug_response = run_program(allocator, &debug_dialect, debug_ptr, env, 100_000_000);
    let print_messages = debug_dialect.log();

    let bytes = node_to_bytes(allocator, ptr)?.len();
    let byte_cost = bytes as u64 * COST_PER_BYTE;
    test_case.byte_cost = Some(byte_cost);

    test_case.print_messages = print_messages
        .into_iter()
        .map(|message| message.message)
        .collect();

    match response {
        Ok(output) => {
            test_case.output = Some(disassemble_value(allocator, output.1));
            test_case.runtime_cost = Some(output.0);
            test_case.total_cost = Some(output.0 + byte_cost);
            test_case.clvm_error = None;
        }
        Err(error) => {
            test_case.clvm_error = Some(match error {
                EvalErr::Raise(ptr) => format!("clvm raise {}", disassemble_value(allocator, ptr)),
                _ => error.to_string(),
            });
            test_case.runtime_cost = None;
            test_case.total_cost = None;
            test_case.output = None;
        }
    }

    match debug_response {
        Ok(output) => {
            test_case.debug_output = Some(disassemble_value(allocator, output.1));
            test_case.debug_clvm_error = None;
        }
        Err(error) => {
            test_case.debug_clvm_error = Some(match error {
                EvalErr::Raise(ptr) => format!("clvm raise {}", disassemble_value(allocator, ptr)),
                _ => error.to_string(),
            });
            test_case.debug_output = None;
        }
    }

    if test_case.debug_output == test_case.output {
        test_case.debug_output = None;
    }

    if test_case.debug_clvm_error == test_case.clvm_error {
        test_case.debug_clvm_error = None;
    }

    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use tempfile::TempDir;

    #[test]
    fn test_cases_are_matched_by_name() {
        let test_case = |name: &str, solution: &str| TestCase {
            name: Some(name.to_string()),
            solution: Some(solution.to_string()),
            ..TestCase::default()
        };
        let names = ["c", "b", "d"].map(|name| Some(name.to_string()));

        let matched = match_test_cases(
            vec![
                test_case("a", "1"),
                test_case("b", "2"),
                test_case("c", "3"),
            ],
            names.clone(),
        );

        assert_eq!(
            matched,
            [
                test_case("c", "3"),
                test_case("b", "2"),
                TestCase {
                    name: names[2].clone(),
                    ..TestCase::default()
                },
            ]
        );
    }

    #[test]
    fn tests() -> Result<()> {
        let failed = run_tests(None, Path::new("../.."), false)?;

        assert!(!failed);

        Ok(())
    }

    /// The timed mode compiles the examples and the std library and reports a positive total.
    #[test]
    fn timed_mode_reports_a_total() -> Result<()> {
        let tmp = temp_dir("timed")?;
        let examples = tmp.path().join("examples");
        fs::create_dir_all(&examples)?;
        fs::write(examples.join("a.rue"), MAIN)?;
        let speed = tmp.path().join("speed");
        fs::create_dir_all(&speed)?;
        fs::write(speed.join("big.rue"), MAIN)?;

        let (total, jobs) = run_timed(tmp.path(), None)?;
        assert!(total > 0.0, "total was {total}");
        assert_eq!(jobs, 2, "the example and the speed file were timed");

        // The filter selects jobs by name, as in the snapshot runs
        let (total, jobs) = run_timed(tmp.path(), Some("a"))?;
        assert!(total > 0.0);
        assert_eq!(jobs, 1);
        let (total, jobs) = run_timed(tmp.path(), Some("big"))?;
        assert!(total > 0.0);
        assert_eq!(jobs, 1);
        let (total, jobs) = run_timed(tmp.path(), Some("no-such-test"))?;
        assert!(total > 0.0, "only std is timed then");
        assert_eq!(jobs, 0);

        Ok(())
    }

    /// A directory under the system temp directory, removed when dropped.
    fn temp_dir(name: &str) -> Result<TempDir> {
        Ok(tempfile::Builder::new()
            .prefix(&format!("rue-tests-{name}-"))
            .tempdir()?)
    }

    /// Writes a fake repo with `tests/variants/` and a base puzzle snapshot, and returns its root.
    fn variants_repo(
        root: &Path,
        manifest: &str,
        variant_yamls: &[(&str, TestFile)],
        base: &TestFile,
    ) -> Result<()> {
        let dir = root.join("tests").join("variants");
        fs::create_dir_all(&dir)?;
        fs::create_dir_all(root.join("examples").join("puzzles"))?;
        fs::write(dir.join("corpus.yaml"), manifest)?;
        fs::write(root.join("examples/puzzles/base.yaml"), to_yaml(base)?)?;
        for (name, file) in variant_yamls {
            fs::write(dir.join(format!("{name}.yaml")), to_yaml(file)?)?;
            fs::write(dir.join(format!("{name}.rue")), MAIN)?;
        }
        Ok(())
    }

    fn case(name: &str, clvm_error: Option<&str>, output: Option<&str>) -> TestCase {
        TestCase {
            name: Some(name.to_string()),
            clvm_error: clvm_error.map(str::to_string),
            output: output.map(str::to_string),
            ..TestCase::default()
        }
    }

    const HARNESS_MANIFEST: &str = r#"
variants:
  - name: base.harmless
    base: examples/puzzles/base
    kind: harmless
    reason: "renames a local"
  - name: base.broken
    base: examples/puzzles/base
    kind: broken
    reason: "drops a check"
    check: attack
    proof: rejects_x
"#;

    #[test]
    fn variants_corpus_accepts_a_well_formed_corpus() -> Result<()> {
        let tmp = temp_dir("variants-ok")?;
        let base = TestFile {
            main: TestCase {
                program: Some("(q . 1)".to_string()),
                ..TestCase::default()
            },
            tests: vec![case("rejects_x", Some("clvm raise ()"), None)],
            ..TestFile::default()
        };
        let harmless = TestFile {
            main: TestCase {
                program: Some("(q . 1)".to_string()),
                ..TestCase::default()
            },
            ..TestFile::default()
        };
        let broken = TestFile {
            main: TestCase {
                program: Some("(q . 2)".to_string()),
                ..TestCase::default()
            },
            tests: vec![case("rejects_x", None, Some("()"))],
            diagnostics: vec!["Warning: flags the variant at main.rue:1:1".to_string()],
            ..TestFile::default()
        };
        let manifest = HARNESS_MANIFEST.replace(
            "    proof: rejects_x\n",
            "    proof: rejects_x\n    diagnostic: \"flags the variant\"\n",
        );
        variants_repo(
            tmp.path(),
            &manifest,
            &[("base.harmless", harmless), ("base.broken", broken)],
            &base,
        )?;

        let mut failed = false;
        check_variants_corpus(tmp.path(), None, &mut failed)?;
        assert!(!failed);
        Ok(())
    }

    #[test]
    fn variants_corpus_catches_each_wrong_shape() -> Result<()> {
        let base = TestFile {
            main: TestCase {
                program: Some("(q . 1)".to_string()),
                ..TestCase::default()
            },
            tests: vec![case("rejects_x", Some("clvm raise ()"), None)],
            ..TestFile::default()
        };

        // A harmless variant whose program differs from the base puzzle's
        let tmp = temp_dir("variants-prog")?;
        let changed = TestFile {
            main: TestCase {
                program: Some("(q . 3)".to_string()),
                ..TestCase::default()
            },
            ..TestFile::default()
        };
        let broken = TestFile {
            main: TestCase {
                program: Some("(q . 2)".to_string()),
                ..TestCase::default()
            },
            tests: vec![case("rejects_x", None, Some("()"))],
            ..TestFile::default()
        };
        variants_repo(
            tmp.path(),
            HARNESS_MANIFEST,
            &[("base.harmless", changed), ("base.broken", broken.clone())],
            &base,
        )?;
        let mut failed = false;
        check_variants_corpus(tmp.path(), None, &mut failed)?;
        assert!(failed, "a harmless variant must produce the base program");

        // A broken variant whose proof case is still refused
        let tmp = temp_dir("variants-proof")?;
        let still_refused = TestFile {
            main: TestCase {
                program: Some("(q . 2)".to_string()),
                ..TestCase::default()
            },
            tests: vec![case("rejects_x", Some("clvm raise ()"), None)],
            ..TestFile::default()
        };
        let harmless = TestFile {
            main: TestCase {
                program: Some("(q . 1)".to_string()),
                ..TestCase::default()
            },
            ..TestFile::default()
        };
        variants_repo(
            tmp.path(),
            HARNESS_MANIFEST,
            &[
                ("base.harmless", harmless.clone()),
                ("base.broken", still_refused),
            ],
            &base,
        )?;
        let mut failed = false;
        check_variants_corpus(tmp.path(), None, &mut failed)?;
        assert!(
            failed,
            "the proof case must flip to accepted in the variant"
        );

        // A manifest entry without a variant file
        let tmp = temp_dir("variants-orphan")?;
        variants_repo(
            tmp.path(),
            HARNESS_MANIFEST,
            &[("base.harmless", harmless.clone())],
            &base,
        )?;
        let mut failed = false;
        check_variants_corpus(tmp.path(), None, &mut failed)?;
        assert!(failed, "every manifest entry needs a variant file");

        // A broken entry without the check that must refuse it, and an unknown kind
        let tmp = temp_dir("variants-kind")?;
        let manifest = r#"
variants:
  - name: base.broken
    base: examples/puzzles/base
    kind: suspicious
    reason: "?"
"#;
        variants_repo(
            tmp.path(),
            manifest,
            &[("base.broken", broken.clone())],
            &base,
        )?;
        let mut failed = false;
        check_variants_corpus(tmp.path(), None, &mut failed)?;
        assert!(failed, "unknown kind must fail");

        let manifest = r#"
variants:
  - name: base.broken
    base: examples/puzzles/base
    kind: broken
    reason: "drops a check"
"#;
        variants_repo(
            tmp.path(),
            manifest,
            &[("base.broken", broken.clone())],
            &base,
        )?;
        let mut failed = false;
        check_variants_corpus(tmp.path(), None, &mut failed)?;
        assert!(failed, "a broken variant must name its check");

        // A broken variant whose program is the base's (the edit touched only a test helper, not
        // the puzzle), and one that doesn't compile at all (no program)
        for broken in [
            TestFile {
                main: TestCase {
                    program: Some("(q . 1)".to_string()),
                    ..TestCase::default()
                },
                tests: vec![case("rejects_x", None, Some("()"))],
                ..TestFile::default()
            },
            TestFile {
                diagnostics: vec!["some error".to_string()],
                ..TestFile::default()
            },
        ] {
            let tmp = temp_dir("variants-notbroken")?;
            variants_repo(
                tmp.path(),
                HARNESS_MANIFEST,
                &[("base.harmless", harmless.clone()), ("base.broken", broken)],
                &base,
            )?;
            let mut failed = false;
            check_variants_corpus(tmp.path(), None, &mut failed)?;
            assert!(
                failed,
                "a broken variant must compile to a program that differs from the base's"
            );
        }

        // A misspelled manifest field is an error, not silently ignored
        let tmp = temp_dir("variants-typo")?;
        let manifest = HARNESS_MANIFEST.replace("proof:", "prooof:");
        variants_repo(
            tmp.path(),
            &manifest,
            &[
                ("base.harmless", harmless.clone()),
                ("base.broken", broken.clone()),
            ],
            &base,
        )?;
        let mut failed = false;
        assert!(
            check_variants_corpus(tmp.path(), None, &mut failed).is_err(),
            "an unknown manifest field must fail to parse"
        );

        // A diagnostic text that no diagnostic of the variant contains
        let tmp = temp_dir("variants-diag-missing")?;
        let manifest = HARNESS_MANIFEST.replace(
            "    proof: rejects_x\n",
            "    proof: rejects_x\n    diagnostic: \"flags the variant\"\n",
        );
        variants_repo(
            tmp.path(),
            &manifest,
            &[
                ("base.harmless", harmless.clone()),
                ("base.broken", broken.clone()),
            ],
            &base,
        )?;
        let mut failed = false;
        check_variants_corpus(tmp.path(), None, &mut failed)?;
        assert!(
            failed,
            "the diagnostic text must appear in a diagnostic of the variant"
        );

        // A diagnostic text that a diagnostic of the base puzzle contains
        let tmp = temp_dir("variants-diag-base")?;
        let base_with = TestFile {
            diagnostics: vec!["Warning: flags the variant at base.rue:1:1".to_string()],
            ..base.clone()
        };
        let broken_with = TestFile {
            diagnostics: vec!["Warning: flags the variant at main.rue:1:1".to_string()],
            ..broken.clone()
        };
        variants_repo(
            tmp.path(),
            &manifest,
            &[
                ("base.harmless", harmless.clone()),
                ("base.broken", broken_with),
            ],
            &base_with,
        )?;
        let mut failed = false;
        check_variants_corpus(tmp.path(), None, &mut failed)?;
        assert!(
            failed,
            "the diagnostic text must not appear in a diagnostic of the base"
        );

        // A diagnostic set on a harmless variant
        let tmp = temp_dir("variants-diag-harmless")?;
        let manifest = HARNESS_MANIFEST.replace(
            "    reason: \"renames a local\"\n",
            "    reason: \"renames a local\"\n    diagnostic: \"flags the variant\"\n",
        );
        variants_repo(
            tmp.path(),
            &manifest,
            &[
                ("base.harmless", harmless.clone()),
                ("base.broken", broken.clone()),
            ],
            &base,
        )?;
        let mut failed = false;
        check_variants_corpus(tmp.path(), None, &mut failed)?;
        assert!(failed, "a harmless variant has no diagnostic");

        Ok(())
    }

    const MAIN: &str = "fn main() -> Int {\n    1\n}\n";

    fn args(args: &[&str]) -> Result<Args, String> {
        parse_args(args.iter().map(ToString::to_string))
    }

    #[test]
    fn parses_args() {
        assert_eq!(args(&[]), Ok(Args::default()));
        assert_eq!(
            args(&["--bless"]),
            Ok(Args {
                bless: true,
                ..Args::default()
            })
        );
        assert_eq!(
            args(&["--time"]),
            Ok(Args {
                time: true,
                ..Args::default()
            })
        );
        assert_eq!(
            args(&["--bless", "--time"]),
            Err("--bless and --time can't be used together".to_string())
        );
        assert_eq!(
            args(&["casting"]),
            Ok(Args {
                filter: Some("casting".to_string()),
                ..Args::default()
            })
        );
        let both = Args {
            bless: true,
            filter: Some("casting".to_string()),
            ..Args::default()
        };
        assert_eq!(args(&["--bless", "casting"]), Ok(both.clone()));
        assert_eq!(args(&["casting", "--bless"]), Ok(both));
        assert!(args(&["--help"]).unwrap().help);
        assert!(args(&["-h"]).unwrap().help);
    }

    #[test]
    fn rejects_bad_args() {
        assert!(args(&["--update"]).is_err());
        assert!(args(&["-b"]).is_err());
        assert!(args(&["one", "two"]).is_err());
    }

    #[test]
    fn diffs_changed_fields() -> Result<()> {
        let expected = TestFile {
            tests: vec![TestCase {
                name: Some("casting".to_string()),
                output: Some("()".to_string()),
                runtime_cost: Some(10),
                ..TestCase::default()
            }],
            diagnostics: vec!["Unused function `f` at main.rue:1:4".to_string()],
            ..TestFile::default()
        };
        let mut actual = expected.clone();
        actual.tests[0].output = Some("1".to_string());
        actual.tests[0].runtime_cost = None;
        actual.diagnostics.clear();
        actual.main.program = Some("(q . 1)".to_string());

        let mut differences = Vec::new();
        diff_values(
            "",
            Some(&serde_json::to_value(&expected)?),
            Some(&serde_json::to_value(&actual)?),
            &mut differences,
        );

        assert_eq!(
            differences,
            [
                "  tests[0] (casting).output:\n    - ()\n    + 1",
                "  tests[0] (casting).runtime_cost:\n    - 10",
                "  diagnostics:\n    - - Unused function `f` at main.rue:1:4",
                "  program:\n    + (q . 1)",
            ]
        );

        Ok(())
    }

    #[test]
    fn diffs_null_and_empty_values() -> Result<()> {
        let expected: Value = serde_saphyr::from_str("output: ''\nstale: null\n")?;
        let actual: Value = serde_saphyr::from_str("output: '1'\n")?;

        let mut differences = Vec::new();
        diff_values("", Some(&expected), Some(&actual), &mut differences);

        assert_eq!(
            differences,
            ["  output:\n    - \"\"\n    + 1", "  stale:\n    - null"]
        );

        Ok(())
    }

    /// A base directory laid out like the repo, with the directories `run_tests` reads.
    fn corpus(name: &str) -> Result<TempDir> {
        let dir = temp_dir(name)?;
        for path in ["tests", "examples", "crates/rue-compiler/src/std"] {
            fs::create_dir_all(dir.path().join(path))?;
        }
        Ok(dir)
    }

    /// Every file under `path`, with its contents.
    fn read_tree(path: &Path) -> Result<BTreeMap<PathBuf, Vec<u8>>> {
        let mut files = BTreeMap::new();
        for entry in fs::read_dir(path)? {
            let path = entry?.path();
            if path.is_dir() {
                files.extend(read_tree(&path)?);
            } else {
                files.insert(path.clone(), fs::read(&path)?);
            }
        }
        Ok(files)
    }

    #[test]
    fn hard_fork_2_compiles_and_runs_for_hard_fork_2() -> Result<()> {
        let dir = corpus("hard_fork_2")?;
        let tests = dir.path().join("tests");
        let source = "test fn hash(value: Bytes) -> Bytes32 {\n    keccak256(value)\n}\n";

        for hard_fork_2 in [false, true] {
            fs::write(tests.join("hash.rue"), source)?;
            fs::write(
                tests.join("hash.yaml"),
                format!(
                    "{}tests:\n- name: hash\n  solution: (\"hello\")\n",
                    if hard_fork_2 {
                        "hard_fork_2: true\n"
                    } else {
                        ""
                    }
                ),
            )?;

            run_tests(None, dir.path(), true)?;

            // The setting is kept, and `keccak256` is only allowed with it
            let file = read_snapshot(&tests.join("hash.yaml"))?;
            assert_eq!(file.hard_fork_2, hard_fork_2);

            if hard_fork_2 {
                assert!(file.diagnostics.is_empty(), "{:?}", file.diagnostics);
                assert_eq!(
                    file.tests[0].output.as_deref(),
                    Some("0x1c8aff950685c2ed4bc3174f3472287b56d9517b9c948127319a09a7a36deac8")
                );
            } else {
                assert!(
                    file.diagnostics
                        .iter()
                        .any(|diagnostic| diagnostic.contains("hard fork 2")),
                    "{:?}",
                    file.diagnostics
                );
            }
        }

        // `operand_limits` has no effect with it, so setting both is an error
        fs::write(
            tests.join("hash.yaml"),
            "operand_limits: true\nhard_fork_2: true\n",
        )?;
        assert!(run_tests(None, dir.path(), true).is_err());

        Ok(())
    }

    #[test]
    fn operand_limits_compile_and_run_with_limits() -> Result<()> {
        let dir = corpus("operand_limits")?;
        let tests = dir.path().join("tests");
        let source = "test fn product(x: Int, flag: Bool) -> Int {\n    let p = x * 3;\n    if flag {\n        p\n    } else {\n        0\n    }\n}\n";
        let solution = format!("(0x{} ())", "01".repeat(257));

        for operand_limits in [false, true] {
            fs::write(tests.join("product.rue"), source)?;
            fs::write(
                tests.join("product.yaml"),
                format!(
                    "{}tests:\n- name: product\n  solution: {solution}\n",
                    if operand_limits {
                        "operand_limits: true\n"
                    } else {
                        ""
                    }
                ),
            )?;

            run_tests(None, dir.path(), true)?;

            // The setting is kept, and with it, the product is kept and fails for the long operand
            let file = read_snapshot(&tests.join("product.yaml"))?;
            let test = &file.tests[0];
            assert_eq!(file.operand_limits, operand_limits);
            assert_eq!(test.solution.as_deref(), Some(solution.as_str()));
            assert_eq!(test.debug_clvm_error, None);
            assert_eq!(test.debug_output, None);

            if operand_limits {
                assert_eq!(test.clvm_error.as_deref(), Some("InvalidOperatorArg: *"));
            } else {
                assert_eq!(test.output.as_deref(), Some("()"));
            }
        }

        Ok(())
    }

    #[test]
    fn bless_keeps_solutions_with_reordered_tests() -> Result<()> {
        let dir = corpus("reordered")?;
        let tests = dir.path().join("tests");
        fs::write(
            tests.join("reordered.rue"),
            "test fn first() {\n    assert 1 == 1;\n}\n\ntest fn second() {\n    assert 2 == 2;\n}\n",
        )?;
        // The snapshot lists the tests in the other order, as if they had been swapped
        fs::write(
            tests.join("reordered.yaml"),
            "tests:\n- name: second\n  solution: (5)\n- name: first\n",
        )?;

        run_tests(None, dir.path(), true)?;

        let file = read_snapshot(&tests.join("reordered.yaml"))?;
        let solutions: Vec<_> = file
            .tests
            .iter()
            .map(|test| (test.name.as_deref(), test.solution.as_deref()))
            .collect();
        assert_eq!(
            solutions,
            [(Some("first"), None), (Some("second"), Some("(5)"))]
        );

        Ok(())
    }

    #[test]
    fn default_run_writes_nothing_and_bless_converges() -> Result<()> {
        let dir = corpus("bless")?;
        let tests = dir.path().join("tests");
        fs::write(tests.join("unformatted.rue"), "fn main()->Int{1}\n")?;
        // An unfinished function at the end of a file without a final newline, where the
        // formatter and the compiler report the syntax error at different positions
        fs::write(tests.join("broken.rue"), "fn main() -> Int {\n    1 +")?;

        let before = read_tree(dir.path())?;
        assert!(run_tests(None, dir.path(), false)?);
        assert_eq!(read_tree(dir.path())?, before);

        // The formatting pass hands files it can't parse on to be checked, not skipped
        let mut failed = false;
        let unparsed = check_formatting_corpus(dir.path(), None, false, &mut failed)?;
        assert!(failed);
        let unparsed: Vec<_> = unparsed.into_iter().map(|(path, _)| path).collect();
        assert_eq!(unparsed, [tests.join("broken.rue")]);

        assert!(run_tests(None, dir.path(), true)?);
        assert_eq!(fs::read_to_string(tests.join("unformatted.rue"))?, MAIN);
        assert!(tests.join("unformatted.yaml").exists());
        assert!(tests.join("broken.yaml").exists());
        assert!(dir.path().join("std_tests.yaml").exists());

        assert!(!run_tests(None, dir.path(), false)?);

        // A key the harness doesn't write fails the check, and `--bless` removes it
        let snapshot = tests.join("unformatted.yaml");
        let blessed = fs::read_to_string(&snapshot)?;
        fs::write(&snapshot, format!("{blessed}stale_field: 5\n"))?;
        let before = read_tree(dir.path())?;
        assert!(run_tests(None, dir.path(), false)?);
        assert_eq!(read_tree(dir.path())?, before);
        assert!(run_tests(None, dir.path(), true)?);
        assert_eq!(fs::read_to_string(&snapshot)?, blessed);
        assert!(!run_tests(None, dir.path(), false)?);

        Ok(())
    }

    #[test]
    fn filter_limits_what_bless_writes() -> Result<()> {
        let dir = corpus("filter")?;
        let tests = dir.path().join("tests");
        let unformatted = "fn main()->Int{1}\n";
        fs::write(tests.join("wanted.rue"), unformatted)?;
        // Without a snapshot
        fs::write(tests.join("other.rue"), unformatted)?;
        // With an out of date snapshot
        fs::write(tests.join("another.rue"), MAIN)?;
        fs::write(tests.join("another.yaml"), "program: (q . 2)\n")?;
        // A new syntax error test whose path matches the filter but whose name doesn't
        fs::create_dir(tests.join("wanted_group"))?;
        fs::write(
            tests.join("wanted_group/broken.rue"),
            "fn main() -> Int {\n",
        )?;

        assert!(run_tests(Some("wanted"), dir.path(), true)?);

        assert_eq!(fs::read_to_string(tests.join("wanted.rue"))?, MAIN);
        assert!(tests.join("wanted.yaml").exists());
        assert_eq!(fs::read_to_string(tests.join("other.rue"))?, unformatted);
        assert!(!tests.join("other.yaml").exists());
        assert_eq!(
            fs::read_to_string(tests.join("another.yaml"))?,
            "program: (q . 2)\n"
        );
        assert!(!tests.join("wanted_group/broken.yaml").exists());

        // The filtered run converges, without checking the syntax error test it didn't run
        assert!(!run_tests(Some("wanted"), dir.path(), false)?);

        Ok(())
    }

    #[test]
    fn names_the_test_that_compiles_a_file() -> Result<()> {
        let dir = temp_dir("test-name")?;
        let project = dir.path().join("group/project");
        fs::create_dir_all(project.join("nested"))?;
        fs::write(dir.path().join("group/project.yaml"), "")?;
        fs::write(dir.path().join("group/single.rue"), MAIN)?;

        assert_eq!(test_name(&dir.path().join("group/single.rue"))?, "single");
        assert_eq!(test_name(&project.join("main.rue"))?, "project");
        assert_eq!(test_name(&project.join("nested/helper.rue"))?, "project");

        Ok(())
    }

    #[test]
    fn parse_errors_need_a_snapshot_that_expects_them() -> Result<()> {
        let dir = temp_dir("parse-errors")?;
        let path = dir.path().join("broken.rue");
        fs::write(&path, "fn main() -> Int {\n")?;

        let Err(FormatError::Parse { diagnostics }) =
            format_source(&fs::read_to_string(&path)?, &FormatOptions::default())
        else {
            panic!("expected a parse error");
        };
        let unparsed = vec![(path, diagnostics)];

        // No snapshot at all
        let mut failed = false;
        check_expected_parse_errors(&unparsed, None, &mut failed)?;
        assert!(failed);

        // A snapshot without the syntax error
        fs::write(
            dir.path().join("broken.yaml"),
            "diagnostics:\n- Something else\n",
        )?;
        let mut failed = false;
        check_expected_parse_errors(&unparsed, None, &mut failed)?;
        assert!(failed);

        // A snapshot with the same syntax errors in another file
        let mut snapshot = TestFile::default();
        for diagnostic in &unparsed[0].1 {
            let message = format!("{} at other.rue:{}", diagnostic.kind, diagnostic.start());
            snapshot.diagnostics.push(message);
        }
        fs::write(dir.path().join("broken.yaml"), to_yaml(&snapshot)?)?;
        let mut failed = false;
        check_expected_parse_errors(&unparsed, None, &mut failed)?;
        assert!(failed);

        // The snapshot the harness writes, which records the syntax error
        let mut failed = false;
        walk_dir(dir.path(), None, true, &mut failed)?;
        let mut failed = false;
        check_expected_parse_errors(&unparsed, None, &mut failed)?;
        assert!(!failed);

        Ok(())
    }
}
