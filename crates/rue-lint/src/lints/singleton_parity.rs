//! `singleton_parity`: a layer that continues its coin's lineage with the odd output, without one
//! of the rules that keep the lineage to one coin.
//!
//! A singleton is a coin with a lineage: each spend creates the one coin that continues it. The
//! layer that does this runs an inner puzzle and wraps a coin that the inner puzzle creates in
//! its own puzzle hash. Which one is decided by the amount: the odd output is the next singleton,
//! and even outputs are left as they are. That's a single coin because of three rules together:
//! only an odd output is wrapped, there's at most one of them in a spend, and the coin's own
//! amount is asserted and odd. The last one is what makes the first two enough: an inner puzzle
//! can create an even coin with the full puzzle hash by itself, whose parent is a singleton too,
//! and it's only its even amount that keeps it from being spent as one.
//!
//! The lint looks at each `CreateCoin` that recreates the coin (as `unchecked_recreate`
//! recognizes them: a puzzle hash that's computed from a `#[curried]` value, or pinned to the
//! coin's own) in a function that has a parity rule: one that computes the parity of a
//! `CreateCoin`'s amount (`amount % 2`, `amount & 1`) on a path that creates the coin, or of the
//! amount that it asserts to be its own. A layer with no parity rule, such as a CAT's, wraps
//! every coin by design and isn't judged. Two things are reported:
//!
//! - **More than one coin can continue the lineage.** A path through the puzzle creates two of
//!   these coins, or creates one in a function that calls itself where nothing limits it to one.
//!   Two shapes are recognized as limited: the coin is only created by the last call (the odd
//!   output is kept in a parameter and wrapped at the end), or a parameter is a flag that every
//!   path that creates the coin requires to be false and passes on as `true`, while every other
//!   path passes on `true` or the flag itself.
//! - **The coin's own amount isn't odd.** On some path that creates the coin, no value that's
//!   asserted to be the coin's amount (by an `AssertMyAmount`, or by an `AssertMyCoinId` whose
//!   id is built with `coinid`, as it is) is required to be odd by an `assert` or the condition
//!   of an `if` around it. Values are told apart by where they're laid out in the solution, not
//!   by the names of their fields, so a check of `(claim as Swapped).amount` is a check of
//!   whatever `Swapped` has there. This is only asked of a puzzle that checks where its coin
//!   comes from (an `AssertMyParentId`, or the parent of an asserted `coinid`, that's built from
//!   a `#[curried]` value) or that computes the parity of its own amount: a layer that does
//!   neither lives inside of a singleton, which has the rule.
//!
//! The analysis ([`rue_hir::solution_flows`]) shares the walk of `malleable_condition`,
//! `passthrough_conditions`, `unbound_announcement` and `unchecked_recreate` for the coins that
//! are recreated and what's asserted, and counts and reads conditions in a pass of its own.
//!
//! Known limits (see the analysis's module docs): a layer whose parity rule isn't recognized
//! isn't judged, unless it also computes the parity of its own amount. That's a parity that's
//! computed in another way than `% 2` or `& 1` (`divmod`, `% 4`, a modulus that's a parameter
//! or that's computed, such as `1 + 1`), by a function that the layer is given as a value, or
//! of an amount that isn't read as the field of a `CreateCoin` where the parity is computed
//! (one that's negated, chosen by an `if`, read back from a tuple, or returned by a helper that
//! does more than bind values and return it). An odd output that's left unwrapped isn't found,
//! and neither is a spend without any odd output; an own amount that the puzzle knows without
//! the solution isn't checked to be odd; a layer that neither checks its parent nor computes the
//! parity of an amount that it asserts isn't asked for the own amount; and everything that
//! `unchecked_recreate` doesn't recognize as a recreation isn't seen here either.
//!
//! Reported though nothing is wrong: a limit that's kept in another way than the two shapes (a
//! count that's compared at the end, a flag in a struct or in the state of a fold, a function
//! that reaches itself through another one, a flag that's compared with `true` or passed on as
//! a named constant), a coin that's built and dropped, a parity that's compared in another way
//! than with 0 or 1 by `==` or `!=`, a check of the own amount that's inside of a function that
//! calls itself, only evaluated some of the time, written with a unary plus, deeper than 32
//! levels into a condition, or read from a struct update (`State { ...state, counter }`) instead
//! of from `state`, an own amount that's read through a cast to another layout or that an `if`
//! chooses, and a helper that checks and asserts its argument where it's called once for each
//! of two amounts.
//!
//! When the analysis runs out of its step budget, the lint says that the function wasn't
//! judged, unless nothing that the function reaches could be a parity rule: no parity is
//! computed, or no `CreateCoin`'s amount is read and no coin of an inner puzzle is wrapped.

use std::collections::HashSet;

use rue_diagnostic::{Lint, Note};
use rue_hir::{ParityRule, RecreateKind};

use crate::{LintContext, LintInput};

pub(crate) const LINTS: &[Lint] = &[Lint::SingletonParity];

pub(crate) fn check(cx: &mut LintContext<'_>, input: &LintInput<'_>) {
    if !cx.is_enabled(Lint::SingletonParity) {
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
                .is_none_or(|srcloc| cx.is_enabled_at(Lint::SingletonParity, srcloc))
        })
        .collect();

    // The same finding can arise once per entrypoint that shares a helper, at the same location
    // in the helper: report it once.
    let mut seen: HashSet<(String, usize, ParityRule)> = HashSet::new();
    let mut seen_budget: HashSet<(String, usize)> = HashSet::new();
    for (symbol, function) in functions {
        let flows = input.solution_flows(cx.db_mut(), symbol);
        for finding in &flows.parity {
            if !seen.insert((
                format!("{:?}", finding.srcloc.source.kind),
                finding.srcloc.span.start,
                finding.rule,
            )) {
                continue;
            }
            let condition = &finding.condition;
            let recreates = match finding.kind {
                RecreateKind::Pinned => "its puzzle hash is pinned to the coin's own",
                RecreateKind::Computed => "its puzzle hash is computed from a `#[curried]` value",
            };
            let (message, note) = match finding.rule {
                ParityRule::Successor => (
                    format!(
                        "This `{condition}` continues the coin's lineage ({recreates}) in a puzzle that decides by an amount's parity which coin does, but nothing limits it to one in a spend, so two coins can claim the same lineage"
                    ),
                    "Raise on a second one: pass a flag along the recursion that's asserted to be false before the coin is created and passed on as `true` from there, or keep the odd output in a parameter and create the coin once at the end; or allow `singleton_parity` if more than one of these coins is meant to be created",
                ),
                ParityRule::OwnAmount => {
                    let subjects: Vec<String> = finding
                        .amounts
                        .iter()
                        .map(|(parameter, path)| {
                            let name = super::solution::parameter_name(cx.db(), *parameter)
                                .unwrap_or_else(|| "(destructured parameter)".to_string());
                            if path.is_empty() {
                                format!("`{name}`")
                            } else {
                                format!("`{name}.{}`", path.join("."))
                            }
                        })
                        .collect();
                    let missing = if subjects.is_empty() {
                        "the amount that the coin holds isn't asserted and required to be odd"
                            .to_string()
                    } else {
                        format!(
                            "the amount that the coin holds ({}) isn't required to be odd",
                            subjects.join(", ")
                        )
                    };
                    (
                        format!(
                            "This `{condition}` continues the coin's lineage ({recreates}) with the odd output, but {missing} on every path that creates it, so an even coin with this puzzle hash, which a spend leaves as it is, can be spent as one that continues the lineage too: two coins can claim the same lineage"
                        ),
                        "Assert the coin's own amount with an `AssertMyAmount`, and that it's odd (`assert my_amount % 2 == 1;`), on every path that creates the coin; or allow `singleton_parity` if the layer is only used inside of one that does",
                    )
                }
            };
            if let Some(diagnostic) =
                cx.report(Lint::SingletonParity, finding.srcloc.clone(), message)
            {
                diagnostic.notes.push(Note::new(note));
            }
        }
        if flows.parity_budget_exceeded
            && let Some(srcloc) = cx.db().hir_srcloc(function.body).cloned()
        {
            // Once per entrypoint, at the function body
            if seen_budget.insert((format!("{:?}", srcloc.source.kind), srcloc.span.start))
                && let Some(diagnostic) = cx.report(
                    Lint::SingletonParity,
                    srcloc,
                    "The analysis step budget ran out before the coins that this function recreates were counted, so one that continues the coin's lineage without its parity rules may not have been reported — split the function up".to_string(),
                )
            {
                diagnostic.notes.push(Note::new(
                    "Split the function up, or allow `singleton_parity` if the coins this function recreates don't continue a lineage",
                ));
            }
        }
    }
}
