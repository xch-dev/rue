//! `unchecked_recreate`: a coin that recreates itself with an amount that isn't tied to the amount
//! it holds.
//!
//! A puzzle only learns what its coin holds from the solution, and the solution can say anything:
//! the chain checks a claim about the coin only when an `AssertMy*` condition asserts it. A puzzle
//! that continues its coin (a vault, a counter, an offer that's taken in parts) outputs a
//! `CreateCoin` for the next one, with an amount that it computes from what it was told. If
//! nothing asserts that, the new coin's amount isn't tied to the amount that this coin holds:
//! whoever provides the solution claims any amount, the puzzle's own checks pass on the claim, and
//! what the new coin doesn't keep leaves the coin with the spend.
//!
//! The lint differs from `malleable_condition` in who it guards against. There, a trusted
//! signature over a value is enough, since the question is whether someone who relays the spend
//! can change it. Here it isn't: whoever signs is the one who makes the claim (the holder of a
//! key that a vault limits, or the owner of a deposit that a protocol pays interest on), and a
//! signature on a wrong amount is still a wrong amount. Only an assertion makes the chain check
//! it.
//!
//! A `CreateCoin` **recreates the coin** when, on some path, its puzzle hash is
//!
//! - **pinned**: a value from the solution that's pinned to the coin's own puzzle hash by an
//!   `AssertMyPuzzleHash`, or as the puzzle hash of the `coinid` that an `AssertMyCoinId` asserts,
//!   which can be output along with it. That's any that isn't in another branch of the same
//!   `if`, and in a loop or a recursive function that one too, since another iteration can take
//!   the other branch, also when the function calls itself through a callee that an `if` chooses
//!   or that's stored in a struct, or through a function that it gives to another one. A pin
//!   counts wherever it may be output, such as in a field of a struct that a helper reads from
//!   or that's given to a call that isn't followed. A pin that a function returns on one path
//!   isn't output along with a coin that it returns on another, when two fields of one call's
//!   result are read in the same place;
//!   or
//! - **computed** from a `#[curried]` value: the puzzle's own hash, which it can only know by
//!   being given it when the coin is created, with the state that the next coin has. A
//!   `#[curried]` puzzle hash as it is, also when it's read back out of a struct or a list that
//!   holds it, and what a `#[curried]` function returns, is a destination instead.
//!
//! It's reported when its amount is built from the solution and, on some path of the amount and
//! some path that outputs it, nothing that it's built from is asserted to be the amount that the
//! coin holds: by an `AssertMyAmount`, or by an `AssertMyCoinId` whose id is built with `coinid`,
//! which holds the amount. An assertion asserts what its value holds on every path that the
//! value takes, and the value itself: after `let my_amount = if first { launcher_amount } else {
//! proof.amount }`, asserting `my_amount` ties `my_amount - withdrawal`, though neither of the
//! two values is asserted on every path. That's only so for a value that the puzzle is told, by
//! the solution or by what's curried: a constant is the same wherever it's written, so asserting
//! `ONE` says nothing about `claimed + ONE`. What a function that calls itself returns is one of
//! what it's given, so asserting `largest(more, claim)` asserts neither `claim` nor anything in
//! `more`: it only ties what's built from that very value, bound once. An assertion of an amount
//! with no solution data in it
//! (`AssertMyAmount { amount: 1 }`, a curried balance) says what the coin holds without the
//! solution, which ties a new amount that's built from a `#[curried]` value. An amount that the
//! puzzle fixes isn't reported, and neither is one that comes out of a call that can't be seen
//! into: a layer that wraps the coins of its inner puzzle has no say in their amounts.
//! Conditions are recognized by opcode, and which path outputs what is the same must analysis as
//! `malleable_condition`'s, so an assertion in one branch of an `if` doesn't cover a recreation
//! in the other, and neither does one that a fold, or a function that calls itself, may drop: an
//! iteration that outputs only a part of what the one before built, and asserts something that
//! its own item picks, leaves the earlier coins with nothing that's asserted. A function calls
//! itself by name, through a callee that the analysis doesn't follow, or through a function that
//! it gives to a callee from outside of the puzzle; if it returns a struct, each field has to
//! keep its own part of what the call inside returned. If it calls itself more than once, also once
//! for each item of a list, what each of those calls returned has to be kept. A helper that it
//! calls is judged along with it: one that calls the function twice and returns the coins of both
//! calls with the assertions of one, or one that calls itself for the rest of a list and drops a
//! part of what that returned, leaves the other calls' coins with nothing that's asserted. What a
//! function builds for a call of itself, such as an accumulator, isn't followed into that call, so
//! what it holds isn't known to be kept. A callee that isn't followed has to return what the
//! function returned as it is, or spread into a list: one that drops a part of it, also through a
//! call of itself, leaves nothing that's known to be kept. A coin in a struct that's given to a
//! call that isn't followed is examined, since the callee can output it. Two fields of what one
//! call returned (`[...out.asserts, ...out.coins]`) are matched by the path that the call returns
//! by. And the right operand of `&&` and `||` is output as it is, so conditions that are cast to
//! `Bool` are found there.
//!
//! The analysis ([`rue_hir::solution_flows`]) shares one walk with `malleable_condition`,
//! `passthrough_conditions` and `unbound_announcement`.
//!
//! Known limits (see the analysis's module docs for the full list): one value in common is
//! enough, so an amount that's built from the asserted one and from others isn't judged further;
//! a recursive function's calls after the first aren't examined, so what only changes in them
//! isn't seen: an amount that's built from another argument there, or a function parameter that's
//! given another function than the first call's, one that drops a part of what the call inside
//! returned or doesn't build the assertion (`...f(go(xs.rest, v, rest_of))`, first called with a
//! function that returns what it's given); an asserted amount that's the right operand of `&&` or
//! `||`, which takes unchecked casts to write, counts as asserted even where the left operand
//! decides;
//! a new amount that's only compared with the asserted one (`assert new_amount > my_amount`) is
//! reported, since checks inside of the program aren't seen; the same expression that's written
//! twice isn't known to be the same value, so a value that an `if` chooses has to be bound once
//! to be asserted and continued; an asserted constant doesn't tie a new amount that's built from
//! the same constant and a value from the solution (`1000 - withdrawal`), named or not; an
//! asserted amount that a recursion computes with the sum so far as an argument has to be bound
//! once, like anything that a recursive call returns; a recursion that gathers its conditions in
//! an accumulator is reported even if it keeps all of them; a puzzle
//! whose parameters aren't marked `#[curried]` is only
//! recognized by a pinned puzzle hash; a coin that's created for another puzzle whose hash is
//! computed from a `#[curried]` value is taken for a recreation, and so is a destination that a
//! recursive function picks out of a curried list; an amount that the puzzle fixes isn't
//! reported, though the coin may hold more; an amount that an inner puzzle chooses isn't judged,
//! even where the layer has rules about it; a `CreateCoin` that's built inside of a function
//! that's given to a callee from outside of the puzzle, or inside of one of several functions
//! that a callee is chosen from, isn't examined; a `CreateCoin` that's built by a cast, passed
//! through from the solution or returned by an inner puzzle isn't examined; a coin id that's
//! hashed with `sha256` instead of `coinid` asserts nothing that's recognized; and that the coin
//! itself is one that the puzzle made (its lineage) isn't checked.

use std::collections::HashSet;

use rue_diagnostic::{Lint, Note};
use rue_hir::{RecreateKind, SymbolId};

use crate::{LintContext, LintInput};

pub(crate) const LINTS: &[Lint] = &[Lint::UncheckedRecreate];

pub(crate) fn check(cx: &mut LintContext<'_>, input: &LintInput<'_>) {
    if !cx.is_enabled(Lint::UncheckedRecreate) {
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
                .is_none_or(|srcloc| cx.is_enabled_at(Lint::UncheckedRecreate, srcloc))
        })
        .collect();

    // The same finding can arise once per entrypoint that shares a helper, at the same location
    // in the helper: report it once.
    let mut seen: HashSet<(String, usize, RecreateKind, Vec<String>)> = HashSet::new();
    let mut seen_budget: HashSet<(String, usize)> = HashSet::new();
    for (symbol, function) in functions {
        let flows = input.solution_flows(cx.db_mut(), symbol);
        for finding in &flows.recreate {
            let subjects: Vec<String> = finding
                .flows
                .iter()
                .map(|(parameter, path)| subject(cx.db(), *parameter, path))
                .collect();
            if !seen.insert((
                format!("{:?}", finding.srcloc.source.kind),
                finding.srcloc.span.start,
                finding.kind,
                subjects.clone(),
            )) {
                continue;
            }
            let condition = &finding.condition;
            let recreates = match finding.kind {
                RecreateKind::Pinned => "its puzzle hash is pinned to the coin's own",
                RecreateKind::Computed => "its puzzle hash is computed from a `#[curried]` value",
            };
            let from = listed(&subjects);
            let message = format!(
                "This `{condition}` recreates the coin ({recreates}) with an amount that's built from the solution ({from}), none of which is asserted to be the amount that the coin holds on every path that outputs it, so the new coin's amount isn't tied to it: whoever provides the solution can claim any amount, and what the new coin doesn't keep is theirs to take"
            );
            if let Some(diagnostic) =
                cx.report(Lint::UncheckedRecreate, finding.srcloc.clone(), message)
            {
                diagnostic.notes.push(Note::new(
                    "Assert the amount that the new one is computed from with an `AssertMyAmount`, or with an `AssertMyCoinId` whose id is built with `coinid`, on every path that recreates the coin (a signature doesn't do this: whoever signs can claim an amount that the coin doesn't hold), or allow `unchecked_recreate` if the new coin's amount doesn't depend on what this coin holds",
                ));
            }
        }
        if flows.budget_exceeded
            && let Some(srcloc) = cx.db().hir_srcloc(function.body).cloned()
        {
            // Once per entrypoint, at the function body
            if seen_budget.insert((format!("{:?}", srcloc.source.kind), srcloc.span.start))
                && let Some(diagnostic) = cx.report(
                    Lint::UncheckedRecreate,
                    srcloc,
                    "The analysis step budget ran out before every condition this function outputs was examined, so a coin that's recreated without its amount being asserted may not have been reported — split the function up".to_string(),
                )
            {
                diagnostic.notes.push(Note::new(
                    "Split the function up, or allow `unchecked_recreate` if the coins this function creates don't depend on what its coin holds",
                ));
            }
        }
    }
}

/// The subject of a flow: the parameter's name plus the path to the value within it.
fn subject(db: &rue_hir::Database, parameter: SymbolId, path: &[String]) -> String {
    let name = super::solution::parameter_name(db, parameter)
        .unwrap_or_else(|| "(destructured parameter)".to_string());
    if path.is_empty() {
        name
    } else {
        format!("{name}.{}", path.join("."))
    }
}

/// The first three subjects, and how many more there are.
fn listed(subjects: &[String]) -> String {
    let mut shown: Vec<String> = subjects
        .iter()
        .take(3)
        .map(|subject| format!("`{subject}`"))
        .collect();
    if subjects.len() > 3 {
        shown.push(format!("{} more", subjects.len() - 3));
    }
    match shown.len() {
        0 => String::new(),
        1 => shown.remove(0),
        _ => {
            let last = shown.pop().unwrap_or_default();
            format!("{} and {last}", shown.join(", "))
        }
    }
}
