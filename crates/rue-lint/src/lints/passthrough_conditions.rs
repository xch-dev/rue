//! `passthrough_conditions`: conditions the puzzle did not build — from the solution, or returned
//! by a function the analysis can't see into — that reach the output as they are.
//!
//! A puzzle's output conditions are usually built by the puzzle itself, but two kinds of value
//! hold conditions the puzzle didn't build, and outputting them as they are hands the choice of
//! conditions to someone else:
//!
//! - **Attacker-chosen.** An unmarked (`#[curried]`-less) entrypoint parameter used as conditions,
//!   or the result of calling a function that is itself solution data. Whoever provides the
//!   solution chooses them, and a relayer can replace them, so they are reported unless a trusted
//!   signature covers the value or an assertion pins it to the coin — the same rule
//!   `malleable_condition` applies to one field, applied here to a whole list. Checking them does
//!   not change who chooses them, so a validation loop does not silence the lint; only a signature
//!   or a pin does.
//! - **Trusted.** The result of calling a `#[curried]` function-typed parameter (an inner puzzle,
//!   fixed when the coin is created), an `extern fn` loaded from a file, or a callee the analysis
//!   can't resolve that carries no solution data. These are a review point rather than an attack:
//!   returning a trusted inner puzzle's conditions untouched is wrong only when the outer puzzle
//!   has rules about outputs (a singleton must wrap the odd `CreateCoin`), and no structural test
//!   separates that from a wrapper meant to pass everything through. So the lint reports the
//!   classic mistake — a result the puzzle never looks at — and stays silent as soon as the puzzle
//!   inspects it (a loop over it, a type guard, a destructuring, an argument to a helper that
//!   reads it).
//!
//! The analysis ([`rue_hir::solution_flows`]) shares one walk with `malleable_condition`: it
//! records each value that reaches the output whole — as the returned list, as the tail of a list
//! (`[a, ...source]`), as a spread before other items (`[...source, a]`), or as a single item —
//! and classifies it after the walk. Bindings, blocks, `if` branches, casts, struct and tuple
//! round trips, and visible helpers that return their parameter are all followed.
//!
//! The two lints cover disjoint facts and can be allowed independently: `malleable_condition`
//! reports solution data in the *fields* of conditions the puzzle builds; this lint reports
//! conditions the puzzle did not build. Known limits (see the analysis's module docs): entrypoints
//! whose return type lists no condition element are skipped; a call result that is taken apart
//! (`inner(..).rest`, a destructure-and-reassemble) is never a whole pass-through; "looks at" is
//! syntactic — any second reference counts, and it need not be on every path; in-program checks
//! (`assert tree_hash(puzzle) == CURRIED_HASH`) are not recognized as binding, and neither is a
//! signature over a value that an `if` chooses (sign each of the values it chooses from); what's
//! only passed on through a recursive call's arguments (an accumulator) is reported by
//! `malleable_condition` alone; a filter that lets
//! a reserved condition through is not detected; and intended pass-through wrappers with a curried
//! inner puzzle warn until allowed.

use std::collections::HashSet;

use rue_diagnostic::{Lint, Note};
use rue_hir::{PassthroughSource, Symbol, SymbolId};

use crate::{LintContext, LintInput};

pub(crate) const LINTS: &[Lint] = &[Lint::PassthroughConditions];

pub(crate) fn check(cx: &mut LintContext<'_>, input: &LintInput<'_>) {
    if !cx.is_enabled(Lint::PassthroughConditions) {
        return;
    }

    // The functions the solution's arguments bind to (see `solution_functions`). Skip
    // entrypoints where the lint is allowed: the analysis is the expensive part, and nothing it
    // finds there would be reported.
    let functions = super::solution::solution_functions(cx, input);
    let functions: Vec<_> = functions
        .into_iter()
        .filter(|(_, function)| {
            cx.db()
                .hir_srcloc(function.body)
                .is_none_or(|srcloc| cx.is_enabled_at(Lint::PassthroughConditions, srcloc))
        })
        .collect();

    // The same finding can arise once per entrypoint that shares a helper, at the same location
    // in the helper: report it once.
    let mut seen: HashSet<(String, usize, PassthroughSource, bool)> = HashSet::new();
    let mut seen_budget: HashSet<(String, usize)> = HashSet::new();
    for (symbol, function) in functions {
        let flows = input.solution_flows(cx.db_mut(), symbol);
        for finding in &flows.passthrough {
            if !seen.insert((
                format!("{:?}", finding.srcloc.source.kind),
                finding.srcloc.span.start,
                finding.source.clone(),
                finding.item,
            )) {
                continue;
            }
            let (message, note) = message(cx.db(), &finding.source, finding.item);
            if let Some(diagnostic) =
                cx.report(Lint::PassthroughConditions, finding.srcloc.clone(), message)
            {
                diagnostic.notes.push(Note::new(note));
            }
        }
        if flows.budget_exceeded
            && let Some(srcloc) = cx.db().hir_srcloc(function.body).cloned()
        {
            // Once per entrypoint, at the function body. It's kept apart from the findings, since a
            // body can be a call that one of them is reported at.
            if seen_budget.insert((format!("{:?}", srcloc.source.kind), srcloc.span.start))
                && let Some(diagnostic) = cx.report(
                    Lint::PassthroughConditions,
                    srcloc,
                    "The analysis step budget ran out before every value this function outputs was examined, so conditions passed through from the solution or an inner puzzle may not have been reported — split the function up".to_string(),
                )
            {
                diagnostic.notes.push(Note::new(
                    "Split the function up, or allow `passthrough_conditions` if whoever provides the solution is trusted to choose these conditions",
                ));
            }
        }
    }
}

/// The subject of a finding: the parameter's name plus the path to the value within it.
fn subject(db: &rue_hir::Database, parameter: SymbolId, path: &[String]) -> String {
    let name = super::solution::parameter_name(db, parameter)
        .unwrap_or_else(|| "(destructured parameter)".to_string());
    if path.is_empty() {
        name
    } else {
        format!("{name}.{}", path.join("."))
    }
}

/// The name of a function symbol, for the `External` message.
fn function_name(db: &rue_hir::Database, function: SymbolId) -> String {
    match db.symbol(function) {
        Symbol::Function(f) => f.name.as_ref().map_or_else(
            || "(anonymous function)".to_string(),
            |name| name.text().to_string(),
        ),
        _ => "(unknown function)".to_string(),
    }
}

/// The message and note for a finding, by source family. The item form says "a condition … is
/// output as it is" where the list form says "conditions … are output as they are".
fn message(db: &rue_hir::Database, source: &PassthroughSource, item: bool) -> (String, String) {
    const SOLUTION_NOTE: &str = "Mark the parameter `#[curried]` if the value is fixed when the coin is created (the marker only documents this; actually currying the value is what fixes it), cover it with a signature by feeding its `tree_hash` to the `message` of an `AggSig*` condition whose key is curried, or allow `passthrough_conditions` if anyone may choose these conditions";
    const TRUSTED_NOTE: &str = "Check or rebuild each condition before returning them (a `for` loop or a recursive function over the list), or allow `passthrough_conditions` here if the inner puzzle is meant to output anything";
    match source {
        PassthroughSource::Solution { parameter, path } => {
            let subject = subject(db, *parameter, path);
            let message = if item {
                format!(
                    "`{subject}` comes from the solution and is output as a condition as it is, which no trusted signature covers and no assertion pins to the coin, so whoever provides the solution chooses that condition, and a relayer can replace it and the spend still succeeds"
                )
            } else {
                format!(
                    "`{subject}` comes from the solution and is output as conditions as it is, which no trusted signature covers and no assertion pins to the coin, so whoever provides the solution chooses those conditions, and a relayer can replace them and the spend still succeeds"
                )
            };
            (message, SOLUTION_NOTE.to_string())
        }
        PassthroughSource::SolutionPuzzle { parameter, path } => {
            let subject = subject(db, *parameter, path);
            let message = if item {
                format!(
                    "`{subject}` comes from the solution and the condition it returns is output as it is; no trusted signature covers `{subject}` and no assertion pins it to the coin, so whoever provides the solution chooses the puzzle that runs and the condition it returns"
                )
            } else {
                format!(
                    "`{subject}` comes from the solution and the conditions it returns are output as they are; no trusted signature covers `{subject}` and no assertion pins it to the coin, so whoever provides the solution chooses the puzzle that runs and every condition it returns"
                )
            };
            (message, SOLUTION_NOTE.to_string())
        }
        PassthroughSource::InnerPuzzle { parameter } => {
            let name = super::solution::parameter_name(db, *parameter)
                .unwrap_or_else(|| "(destructured parameter)".to_string());
            let message = if item {
                format!(
                    "The condition `{name}` returns is output as it is, and this puzzle never looks at it, so the inner puzzle can output any condition, including the ones this puzzle is meant to control (a coin it should wrap, an announcement or message it reserves)"
                )
            } else {
                format!(
                    "The conditions `{name}` returns are output as they are, and this puzzle never looks at them, so the inner puzzle can output any condition, including the ones this puzzle is meant to control (a coin it should wrap, an announcement or message it reserves)"
                )
            };
            (message, TRUSTED_NOTE.to_string())
        }
        PassthroughSource::External { function } => {
            let name = function_name(db, *function);
            let message = if item {
                format!(
                    "The condition `{name}` returns is output as it is, and this puzzle never looks at it; `{name}` is loaded from a file, so this analysis can't see which condition that is"
                )
            } else {
                format!(
                    "The conditions `{name}` returns are output as they are, and this puzzle never looks at them; `{name}` is loaded from a file, so this analysis can't see which conditions those are"
                )
            };
            (message, TRUSTED_NOTE.to_string())
        }
        PassthroughSource::Computed => {
            let message = if item {
                "The condition returned by a call this analysis cannot see into (an if-selected or computed callee) is output as it is, and this puzzle never looks at it, so the callee can output any condition, including the ones this puzzle is meant to control".to_string()
            } else {
                "The conditions returned by a call this analysis cannot see into (an if-selected or computed callee) are output as they are, and this puzzle never looks at them, so the callee can output any condition, including the ones this puzzle is meant to control".to_string()
            };
            (message, TRUSTED_NOTE.to_string())
        }
    }
}
