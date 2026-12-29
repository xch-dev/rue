//! `rue attack`: searches for solutions that make a puzzle break a property, and prints each one
//! with the conditions that it produced and the command that replays it.
//!
//! The search itself is `rue_attack`. What's here finds the entrypoint, reads the property file
//! and the examples, and reports.
//!
//! The exit code is 1 if a property is broken. If none is, it's 3 if a property wasn't checked
//! on any spend (no solution was accepted, or a property of the property file failed to run on
//! every one that was), and 0 otherwise: also for a search that stopped at `--max-total-cost`
//! after it checked some spends, or that had no room to keep every spend, which the report says
//! and the code doesn't. Like the number of runs, those limits are how long the search may take
//! and how much it may keep, and no search is ever complete.

use std::{collections::HashSet, path::Path, process};

use anyhow::Result;
use clap::{Parser, value_parser};
use clvmr::{Allocator, NodePtr, run_program, serde::node_to_bytes};
use colored::Colorize;
use rue_attack::{Builtin, Config, Finding, Property, Report, Target, Value, Verdict, Witness};
use rue_clvm::{assemble_for, disassemble_value};
use rue_compiler::{Compiler, normalize_path};
use rue_hir::{Hir, Namespace, Symbol, SymbolId};
use rue_lir::DebugDialect;
use serde_json::{Value as Json, json};

use crate::{
    BUDGET_RAN_OUT, FormatArgs, LintArgs, LoadedProject, OutputFormat, REFUSED, TargetArgs,
    diagnostic_error, load_project, wrong_call,
};

#[derive(Debug, Parser)]
pub struct AttackArgs {
    /// The file of the puzzle, whose `main` is attacked
    file: String,
    /// A file of properties and examples, written in Rue. Each exported function with parameters
    /// is a property: it's called with the conditions, the solution and the curried values of
    /// every spend that's accepted (`fn(conditions: List<Condition>, solution: .., curried: ..)
    /// -> Bool`, with as many of the three as it needs), and the property is broken where it
    /// returns `false`. Every other export is an example: a constant, or a function without
    /// parameters, whose value is the list of arguments of a spend that the puzzle accepts,
    /// curried values first, which the search starts from. Only what the file itself exports
    /// counts, not what a module in it does
    properties: Option<String>,
    /// Attack this export of the file instead of `main`
    #[clap(short, long)]
    export: Option<String>,
    /// Take the first N parameters as curried, whatever is marked `#[curried]`: for a puzzle
    /// whose parameters aren't marked
    #[clap(long, value_name = "N")]
    curried: Option<usize>,
    /// Only check this property: `malleable`, `overspend`, `unsigned`, or one from the property
    /// file (can be repeated)
    #[clap(long = "property", value_name = "NAME")]
    only: Vec<String>,
    /// Don't check this property (can be repeated)
    #[clap(long, value_name = "NAME")]
    skip: Vec<String>,
    /// An example as CLVM text: the list of arguments of a spend that the puzzle accepts,
    /// curried values first, as `rue debug` takes it (can be repeated)
    #[clap(long = "solution", value_name = "CLVM")]
    solutions: Vec<String>,
    /// How many solutions to run
    #[clap(long, default_value_t = 20_000, value_parser = value_parser!(u64).range(1..))]
    runs: u64,
    /// What the random choices are made from. The same seed finds the same solutions
    #[clap(long, default_value_t = 0)]
    seed: u64,
    #[clap(flatten)]
    target: TargetArgs,
    #[clap(flatten)]
    lints: LintArgs,
    #[clap(flatten)]
    pub(crate) format: FormatArgs,
    /// The maximum cost of one run, after which the solution is refused. It's far below the
    /// cost limit of a block, which a spend that's worth making doesn't come close to, so that
    /// a solution that only makes the puzzle run long doesn't hold up the search
    #[clap(
        long,
        value_name = "COST",
        default_value_t = DEFAULT_MAX_COST,
        // clvmr treats a limit of 0 as no limit at all
        value_parser = value_parser!(u64).range(1..)
    )]
    max_cost: u64,
    /// The maximum cost of all runs together, after which the search stops, however many
    /// solutions it has run: the cost limit of a block, by default. A run that fails counts as
    /// what it had cost by then, and a property's run counts too. So does reading what a run
    /// output: 100 for every atom and pair of it, and 1 for every byte
    #[clap(
        long,
        value_name = "COST",
        default_value_t = rue_lir::MAX_BLOCK_COST,
        value_parser = value_parser!(u64).range(1..)
    )]
    max_total_cost: u64,
}

/// The default cost limit of one run, which is more than any spend in this repository's tests
/// costs to run (12.4 million).
const DEFAULT_MAX_COST: u64 = 20_000_000;

/// The function that a symbol is built as when it's the program: the function itself, or the one
/// that an exported constant names, through casts and other constants.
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

/// The value as CLVM text.
fn text(value: &Value) -> String {
    let mut allocator = Allocator::new();
    match value.to_node(&mut allocator) {
        Ok(node) => disassemble_value(&allocator, node),
        Err(error) => format!("<{error}>"),
    }
}

fn hex_of(value: &Value) -> String {
    let mut allocator = Allocator::new();
    value
        .to_node(&mut allocator)
        .ok()
        .and_then(|node| node_to_bytes(&allocator, node).ok())
        .map(hex::encode)
        .unwrap_or_default()
}

/// A word of a shell command, quoted if it has to be.
fn shell_word(word: &str) -> String {
    if !word.is_empty()
        && word
            .chars()
            .all(|c| c.is_ascii_alphanumeric() || "-_./=".contains(c))
    {
        word.to_string()
    } else {
        format!("'{}'", word.replace('\'', "'\\''"))
    }
}

/// What to say about the puzzle in the commands and the report.
struct Subject<'a> {
    args: &'a AttackArgs,
    hard_fork_2: bool,
}

impl Subject<'_> {
    /// The flags of `rue build` that build the same program.
    fn build_flags(&self) -> String {
        let mut flags = String::new();
        if let Some(export) = &self.args.export {
            flags.push_str(" --export ");
            flags.push_str(&shell_word(export));
        }
        if self.args.target.operand_limits {
            flags.push_str(" --operand-limits");
        }
        if self.args.target.hard_fork_2 {
            flags.push_str(" --hard-fork-2");
        }
        flags
    }

    /// The flags of `rue debug` that run it the same way.
    fn debug_flags(&self) -> String {
        let mut flags = String::new();
        if self.args.target.operand_limits {
            flags.push_str(" --operand-limits");
        }
        if self.args.target.hard_fork_2 {
            flags.push_str(" --hard-fork-2");
        }
        flags
    }

    /// The command that runs the puzzle with the arguments. They're given as text where reading
    /// the text gives the same arguments back, and as hex otherwise: an atom such as `0x0001`
    /// is written as it is, but one that's written as a string may not be, and a solution that
    /// is one negative number would be read as a flag.
    fn replay(&self, arguments: &Value) -> String {
        // Neither the file nor the arguments may look like a flag: a file such as `-x.rue` is
        // given as `./-x.rue`, and a negative number as hex
        let file = if self.args.file.starts_with('-') {
            shell_word(&format!("./{}", self.args.file))
        } else {
            shell_word(&self.args.file)
        };
        let as_text = text(arguments);
        let mut allocator = Allocator::new();
        let same = !as_text.contains('\'')
            && !as_text.starts_with('-')
            && assemble_for(&mut allocator, &as_text, self.hard_fork_2)
                .ok()
                .and_then(|node| Value::from_node(&allocator, node))
                .is_some_and(|read| read == *arguments);

        if same {
            format!(
                "rue debug{} \"$(rue build {file}{})\" '{as_text}'",
                self.debug_flags(),
                self.build_flags()
            )
        } else {
            format!(
                "rue debug -x{} \"$(rue build -x {file}{})\" {}",
                self.debug_flags(),
                self.build_flags(),
                hex_of(arguments)
            )
        }
    }
}

/// The conditions of an output, each as text.
fn conditions(output: &Value) -> Vec<String> {
    output.items().0.into_iter().map(text).collect()
}

/// The conditions that one output has and the other doesn't, each as text.
fn only_in(output: &Value, other: &Value) -> Vec<String> {
    let mut others: Vec<&Value> = other.items().0;
    let mut only = Vec::new();
    for condition in output.items().0 {
        if let Some(index) = others.iter().position(|other| *other == condition) {
            others.swap_remove(index);
        } else {
            only.push(text(condition));
        }
    }
    only
}

fn witness_json(subject: &Subject<'_>, witness: &Witness) -> Json {
    let arguments = witness.arguments();
    json!({
        "curried": witness.curried.iter().map(text).collect::<Vec<_>>(),
        "solution": text(&witness.solution),
        "arguments": text(&arguments),
        "arguments_hex": hex_of(&arguments),
        "conditions": conditions(&witness.output),
        "replay": subject.replay(&arguments),
    })
}

fn report_json(
    subject: &Subject<'_>,
    entrypoint: &str,
    report: &Report,
    example_names: &[String],
) -> Json {
    let properties: Vec<Json> = report
        .verdicts
        .iter()
        .map(|(name, verdict)| match verdict {
            Verdict::Broken(finding) => json!({
                "name": name,
                "status": "broken",
                "message": finding.message,
                "witnesses": finding
                    .witnesses
                    .iter()
                    .map(|witness| witness_json(subject, witness))
                    .collect::<Vec<_>>(),
            }),
            Verdict::Held => json!({ "name": name, "status": "not_broken" }),
            Verdict::NotApplicable(reason) => {
                json!({ "name": name, "status": "not_applicable", "reason": reason })
            }
            Verdict::NotChecked(reason) => {
                json!({ "name": name, "status": "not_checked", "reason": reason })
            }
        })
        .collect();

    let examples_refused: Vec<Json> = report
        .examples_refused
        .iter()
        .map(|&(index, reason)| json!({ "example": example_names[index], "reason": reason }))
        .collect();

    json!({
        "type": "attack",
        "file": subject.args.file,
        "entrypoint": entrypoint,
        "seed": subject.args.seed,
        "runs": report.runs,
        "accepted": report.accepted,
        "out_of_cost": report.out_of_cost,
        "out_of_room": report.out_of_room,
        "curried_sets": report.deployments,
        "refused": report.refused,
        "examples_refused": examples_refused,
        "property_errors": report.property_errors,
        "property_checks": report.property_checks,
        "properties": properties,
    })
}

fn print_witness(subject: &Subject<'_>, target: &Target, label: &str, witness: &Witness) {
    let curried = target.curried();
    if !label.is_empty() {
        println!("  {label}");
    }
    for (parameter, value) in target.parameters.iter().zip(&witness.curried) {
        println!("    curried {} = {}", parameter.name, text(value));
    }
    println!("    solution: {}", text(&witness.solution));
    if curried == 0 {
        println!("    conditions:");
    } else {
        println!("    conditions (with those curried values):");
    }
    for condition in conditions(&witness.output) {
        println!("      {condition}");
    }
    println!("    replay: {}", subject.replay(&witness.arguments()));
}

fn print_finding(subject: &Subject<'_>, target: &Target, finding: &Finding) {
    if let [first, second] = finding.witnesses.as_slice() {
        print_witness(subject, target, "first solution", first);
        print_witness(subject, target, "second solution", second);
        println!("  only the first outputs:");
        for condition in only_in(&first.output, &second.output) {
            println!("      {condition}");
        }
        println!("  only the second outputs:");
        for condition in only_in(&second.output, &first.output) {
            println!("      {condition}");
        }
    } else {
        for witness in &finding.witnesses {
            print_witness(subject, target, "", witness);
        }
    }
}

fn print_report(subject: &Subject<'_>, target: &Target, entrypoint: &str, report: &Report) {
    println!(
        "{}",
        format!(
            "Attacked `{entrypoint}` in {}: {} runs, {} accepted, {} set{} of curried values, seed {}",
            subject.args.file,
            report.runs,
            report.accepted,
            report.deployments,
            if report.deployments == 1 { "" } else { "s" },
            subject.args.seed,
        )
        .cyan()
        .bold()
    );

    for (name, verdict) in &report.verdicts {
        match verdict {
            Verdict::Broken(finding) => {
                println!(
                    "{}",
                    format!("{name}: broken: {}", finding.message).red().bold()
                );
                print_finding(subject, target, finding);
            }
            Verdict::Held => println!("{name}: not broken"),
            Verdict::NotApplicable(reason) => println!("{name}: not applicable ({reason})"),
            Verdict::NotChecked(reason) => {
                println!("{}", format!("{name}: not checked ({reason})").yellow());
            }
        }
    }

    if report.out_of_cost {
        println!(
            "{}",
            "The search stopped early: its runs together cost more than `--max-total-cost`."
                .yellow()
        );
    }

    if report.out_of_room {
        println!(
            "{}",
            "The search kept as many spends as it has room for (256 MB): the spends after those were compared with them, and not with each other."
                .yellow()
        );
    }

    for (name, count) in &report.property_errors {
        let checks = report
            .property_checks
            .get(name)
            .copied()
            .unwrap_or_default();
        println!(
            "{}",
            format!(
                "`{name}` failed to run on {count} of the {} accepted spends that it was run on, which says nothing about them",
                count + checks
            )
            .yellow()
        );
    }

    if report.accepted == 0 {
        println!(
            "{}",
            "No solution was accepted, so nothing was checked. Give an example of a spend that the puzzle accepts with `--solution`, or in a property file."
                .yellow()
                .bold()
        );
        let mut refused: Vec<_> = report.refused.iter().collect();
        refused.sort_by_key(|&(_, count)| std::cmp::Reverse(*count));
        for (reason, count) in refused {
            println!("  {count} refused: {reason}");
        }
    }
}

/// What a property file gives: its properties, and its examples with their names.
struct PropertyFile {
    properties: Vec<Property>,
    examples: Vec<(String, Value)>,
}

/// The properties and the examples of a property file.
fn load_properties(args: &AttackArgs, file: &str) -> Result<PropertyFile> {
    let mut allocator = Allocator::new();

    let LoadedProject {
        mut ctx,
        tree,
        base_path,
        ..
    } = load_project(
        Some(file),
        false,
        &args.lints,
        args.target,
        args.format.format,
        false,
    )?;

    let kind = normalize_path(Path::new(file))?;

    let exports = tree
        .exports(&mut ctx, &mut allocator, Some(&kind), None, &base_path)
        .map_err(|error| diagnostic_error(error, &base_path, args.format.format))?;

    let mut properties = Vec::new();
    let mut examples = Vec::new();

    // What a module of the file exports isn't looked at, which is better said than left to be
    // found out
    let scope = tree
        .find(&kind)
        .map(|file| ctx.module(file.module).scope)
        .ok_or_else(|| wrong_call(format!("The property file `{file}` wasn't found")))?;
    if let Some((module, _)) = ctx
        .scope(scope)
        .exported_items(Namespace::Module)
        .into_iter()
        .next()
    {
        return Err(wrong_call(format!(
            "The property file exports the module `{module}`, and only the functions and constants that the file itself exports are properties and examples"
        )));
    }

    for export in exports {
        // A property is a function with parameters, also by the name of a constant
        let function = entrypoint_function(&ctx, export.symbol)
            .and_then(|symbol| match ctx.symbol(symbol) {
                Symbol::Function(function) => Some(function.clone()),
                _ => None,
            })
            .filter(|function| !function.parameters.is_empty());

        if let Some(function) = function {
            let bool = ctx.builtins().types.bool;
            if !ctx.is_assignable(function.return_type, bool) {
                let returns = ctx.type_name(function.return_type);
                return Err(wrong_call(format!(
                    "The property `{}` returns `{returns}`, and a property returns `Bool`",
                    export.name
                )));
            }
            // The conditions, the solution and the curried values. A fourth parameter would
            // read past them, and fail on every spend
            if function.parameters.len() > 3 {
                return Err(wrong_call(format!(
                    "The property `{}` has {} parameters, and a property has at most three: the conditions, the solution and the curried values",
                    export.name,
                    function.parameters.len()
                )));
            }
            if Builtin::ALL
                .iter()
                .any(|builtin| builtin.name() == export.name)
            {
                return Err(wrong_call(format!(
                    "The property `{}` has the name of a built-in property",
                    export.name
                )));
            }
            properties.push(Property {
                name: export.name,
                program: node_to_bytes(&allocator, export.ptr)?,
            });
        } else {
            // Its value is the arguments of a spend
            let dialect = DebugDialect::new(ctx.target().flags(), false).with_printer(|_| {});
            let output = run_program(
                &mut allocator,
                &dialect,
                export.ptr,
                NodePtr::NIL,
                args.max_cost,
            )
            .map_err(|error| {
                wrong_call(format!(
                    "The example `{}` failed to run: {error}",
                    export.name
                ))
            })?
            .1;
            let value = Value::from_node(&allocator, output)
                .ok_or_else(|| wrong_call(format!("The example `{}` is too large", export.name)))?;
            examples.push((export.name, value));
        }
    }

    if properties.is_empty() && examples.is_empty() {
        return Err(wrong_call(format!(
            "The property file `{file}` exports nothing: a property is an exported function with parameters, and an example is any other export"
        )));
    }

    Ok(PropertyFile {
        properties,
        examples,
    })
}

pub(crate) fn attack(args: &AttackArgs) -> Result<()> {
    let mut allocator = Allocator::new();

    let LoadedProject {
        entrypoint,
        mut ctx,
        tree,
        base_path,
        ..
    } = load_project(
        Some(&args.file),
        false,
        &args.lints,
        args.target,
        args.format.format,
        false,
    )?;

    let path = Path::new(&args.file);
    let kind = if path.is_dir() {
        normalize_path(&entrypoint.join("main.rue"))?
    } else {
        normalize_path(path)?
    };

    let (name, symbol, program) = if let Some(export) = &args.export {
        let Some(export) = tree
            .exports(
                &mut ctx,
                &mut allocator,
                Some(&kind),
                Some(export),
                &base_path,
            )
            .map_err(|error| diagnostic_error(error, &base_path, args.format.format))?
            .into_iter()
            .next()
        else {
            return Err(wrong_call(format!("Export `{export}` not found")));
        };
        (export.name, export.symbol, export.ptr)
    } else {
        let main = tree
            .find(&kind)
            .and_then(|file| ctx.scope(ctx.module(file.module).scope).symbol("main"));
        let program = tree
            .main(&mut ctx, &mut allocator, &kind, base_path.clone())
            .map_err(|error| diagnostic_error(error, &base_path, args.format.format))?;
        let (Some(main), Some(program)) = (main, program) else {
            return Err(wrong_call(
                "No `main` function found (you can specify an entrypoint with `--export`)",
            ));
        };
        ("main".to_string(), main, program)
    };

    let Some(function) = entrypoint_function(&ctx, symbol) else {
        return Err(wrong_call(format!(
            "`{name}` isn't a function, so it takes no solution to attack"
        )));
    };

    let flags = ctx.target().flags();
    let hard_fork_2 = ctx.target().hard_fork_2;
    let bytes = node_to_bytes(&allocator, program)?;

    let Some(mut target) = Target::new(&mut ctx, function, bytes, flags) else {
        return Err(wrong_call(format!("`{name}` isn't a function")));
    };

    if let Some(curried) = args.curried {
        // A spread parameter is the rest of the solution, so it can't be curried
        let most = target.parameters.len() - usize::from(target.spread);
        if curried > most {
            return Err(wrong_call(format!(
                "`{name}` has {most} parameters that can be curried, not {curried}"
            )));
        }
        for (index, parameter) in target.parameters.iter_mut().enumerate() {
            parameter.curried = index < curried;
        }
    }

    let PropertyFile {
        properties,
        examples: named_examples,
    } = match &args.properties {
        Some(file) => load_properties(args, file)?,
        None => PropertyFile {
            properties: Vec::new(),
            examples: Vec::new(),
        },
    };

    let mut example_names = Vec::new();
    let mut examples = Vec::new();

    for (name, value) in named_examples {
        example_names.push(format!("`{name}`"));
        examples.push(value);
    }

    for (index, solution) in args.solutions.iter().enumerate() {
        example_names.push(format!("`--solution` {}", index + 1));
        let node = assemble_for(&mut allocator, solution, hard_fork_2)
            .map_err(|error| wrong_call(format!("invalid solution: {error}")))?;
        examples.push(
            Value::from_node(&allocator, node)
                .ok_or_else(|| wrong_call("the solution is too large"))?,
        );
    }

    // Which properties are checked
    let known: Vec<String> = Builtin::ALL
        .iter()
        .map(|builtin| builtin.name().to_string())
        .chain(properties.iter().map(|property| property.name.clone()))
        .collect();

    for name in args.only.iter().chain(&args.skip) {
        if !known.contains(name) {
            return Err(wrong_call(format!(
                "There's no property `{name}` (there's {})",
                known
                    .iter()
                    .map(|name| format!("`{name}`"))
                    .collect::<Vec<_>>()
                    .join(", ")
            )));
        }
    }

    let checked = |name: &str| {
        (args.only.is_empty() || args.only.iter().any(|only| only == name))
            && !args.skip.iter().any(|skip| skip == name)
    };

    let config = Config {
        seed: args.seed,
        runs: args.runs,
        max_cost: args.max_cost,
        max_total_cost: args.max_total_cost,
        examples,
        builtins: Builtin::ALL
            .into_iter()
            .filter(|builtin| checked(builtin.name()))
            .collect(),
    };

    let properties: Vec<Property> = properties
        .into_iter()
        .filter(|property| checked(&property.name))
        .collect();

    if config.builtins.is_empty() && properties.is_empty() {
        return Err(wrong_call(
            "No property is left to check: `--property` and `--skip` leave none",
        ));
    }

    let report = rue_attack::attack(&target, &properties, &config)
        .map_err(|error| anyhow::anyhow!("couldn't load the program: {error}"))?;

    let subject = Subject { args, hard_fork_2 };

    if args.format.format == OutputFormat::Json {
        println!("{}", report_json(&subject, &name, &report, &example_names));
    } else {
        // An example that the puzzle refuses is still where the curried values come from, but
        // it says nothing about the coin, and it's more likely a mistake than not. The record
        // has them in the JSON format
        for &(index, reason) in &report.examples_refused {
            eprintln!(
                "{}",
                format!(
                    "Warning: the example {} isn't accepted: {reason}",
                    example_names[index]
                )
                .yellow()
                .bold()
            );
        }
        print_report(&subject, &target, &name, &report);
    }

    // Like the other commands: refused if a property is broken. If none is and one wasn't
    // checked on any spend, the search ran out before it said anything about it, which a
    // script must not take for "not broken"
    if report.broken() {
        process::exit(i32::from(REFUSED));
    }
    if report.unchecked() {
        process::exit(i32::from(BUDGET_RAN_OUT));
    }

    Ok(())
}
