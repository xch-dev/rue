//! `unsigned_fee`: a signature that doesn't cover the amount that the coin holds, output with
//! nothing else that says it.
//!
//! A spend's fee isn't written in any condition. It's what's left: the amount that the coin
//! holds, minus the amounts of the coins that the spend creates. `malleable_condition` asks
//! whether someone who relays the spend can change the second of those. This lint asks about the
//! first: whether what's signed says what the coin holds. If it doesn't, the signature is as
//! valid for another coin that holds more, with the same solution and the same outputs, and the
//! difference is a fee that nobody agreed to. Whoever relays the spend can take it, by adding a
//! spend of their own that creates a coin with it.
//!
//! `AggSigMe` appends the coin's id to the message, which holds the amount, and `AggSigAmount`,
//! `AggSigPuzzleAmount` and `AggSigParentAmount` append the amount itself. The other four don't:
//!
//! | Condition | The same signature is valid for |
//! | --- | --- |
//! | `AggSigPuzzle` | every coin with the same puzzle hash |
//! | `AggSigParent` | every coin with the same parent |
//! | `AggSigParentPuzzle` | every coin with the same parent and puzzle hash, which can only differ in its amount |
//! | `AggSigUnsafe` | every coin whose puzzle asks for it |
//!
//! One of those four is reported, whatever its key and its message are, unless something that's
//! output on every path that outputs it says what the coin holds:
//!
//! - a signature that does, by a key that the solution doesn't choose: the spend can't be moved
//!   to another amount without that key signing again;
//! - an `AssertMyAmount`, or an `AssertMyCoinId`, of a value with no solution data in it: the
//!   puzzle fixes what the coin holds. A value that's built from a `#[curried]` one only says so
//!   for a coin with the same curried values, which is enough for `AggSigPuzzle` and
//!   `AggSigParentPuzzle` and not for the other two, whose signatures are also valid for the same
//!   puzzle with another amount curried in;
//! - such an assertion of a value from the solution that's signed, all of it, by any kind of
//!   signature whose key the solution doesn't choose: whoever signs is told the amount. For an
//!   `AssertMyCoinId` whose id is built with `coinid`, it's the amount in it that has to be;
//! - a `CreateCoin` whose amount is built from the asserted amount on every path: the coin is
//!   created with what's left, so if the coin holds more, that goes to the new coin and not to
//!   the fee. This is how a signature that's meant for every coin of a puzzle is used.
//!
//! Conditions are recognized by opcode, and which path outputs what is the same must analysis as
//! `malleable_condition`'s: what's in one branch of an `if` says nothing on the other, and
//! neither does what a fold, or a function that calls itself, may drop.
//!
//! The amount has to be the same one on every path. Two branches that each assert a fixed
//! amount, but not the same one, say nothing: unsigned solution data picks the branch, and with
//! it which coin the signature spends. That holds for a signature that's output next to the
//! `if`, and for one that's output inside of each branch, unless the two messages are written
//! with different tags (`tree_hash(("large", payment))` and `tree_hash(("small", payment))`),
//! so that a signature for one path isn't valid on the other. A cosigner for this coin, a signed
//! amount and a coin with what's left each count on their own path, whatever the other one has.
//!
//! The analysis ([`rue_hir::solution_flows`]) shares one walk with `malleable_condition`,
//! `passthrough_conditions`, `unbound_announcement`, `unchecked_recreate` and
//! `singleton_parity`.
//!
//! Known limits (see the analysis's module docs for the full list): a signature that covers the
//! outputs but not the amount is reported even where no coin is created next to it, such as in a
//! puzzle that only signs for a layer around it, or where the conditions that it signs assert
//! the coin's id themselves, which the puzzle doesn't require; that the same signature spends
//! another coin with the same amount isn't reported, since nothing goes to the fee; an amount
//! that's computed from the asserted one is taken for what's left however it's computed, also
//! where it doesn't grow with what the coin holds (`my_amount % 2`); a signature that's built by a cast or as a raw
//! pair, passed through from the solution or returned by an inner puzzle isn't examined, and
//! neither is what an inner puzzle signs or asserts, or what a const expression gets out of an
//! `extern fn`; checks inside of the program
//! (`assert my_amount == expected`) aren't seen; and two branches with different fixed amounts
//! are reported also where a signed value or a `#[curried]` flag picks the branch, and where
//! the messages only differ by a tag that isn't a literal in a `tree_hash`.

use std::collections::HashSet;

use rue_diagnostic::{Lint, Note};

use crate::{LintContext, LintInput};

pub(crate) const LINTS: &[Lint] = &[Lint::UnsignedFee];

pub(crate) fn check(cx: &mut LintContext<'_>, input: &LintInput<'_>) {
    if !cx.is_enabled(Lint::UnsignedFee) {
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
                .is_none_or(|srcloc| cx.is_enabled_at(Lint::UnsignedFee, srcloc))
        })
        .collect();

    // The same finding can arise once per entrypoint that shares a helper, at the same location
    // in the helper: report it once.
    let mut seen: HashSet<(String, usize, i64)> = HashSet::new();
    let mut seen_budget: HashSet<(String, usize)> = HashSet::new();
    for (symbol, function) in functions {
        let flows = input.solution_flows(cx.db_mut(), symbol);
        for finding in &flows.fee {
            if !seen.insert((
                format!("{:?}", finding.srcloc.source.kind),
                finding.srcloc.span.start,
                finding.opcode,
            )) {
                continue;
            }
            let condition = &finding.condition;
            // What the signed message ends with, and the coins that the signature is valid for
            let (covers, valid_for) = match finding.opcode {
                43 => (
                    "only the coin's parent",
                    "another coin with the same parent",
                ),
                44 => (
                    "only the coin's puzzle hash",
                    "another coin with the same puzzle",
                ),
                48 => (
                    "only the coin's parent and puzzle hash",
                    "another coin with the same parent and puzzle, which can only differ in its amount",
                ),
                _ => (
                    "nothing of the coin",
                    "any other coin whose puzzle asks for it",
                ),
            };
            let message = format!(
                "This `{condition}` covers {covers}, and nothing that's output with it on every path says what the coin holds, so the fee isn't part of what's signed: the same signature spends {valid_for}, and if that coin holds more, the difference is a fee that whoever relays the spend can take"
            );
            if let Some(diagnostic) = cx.report(Lint::UnsignedFee, finding.srcloc.clone(), message)
            {
                diagnostic.notes.push(Note::new(
                    "Sign with `AggSigMe`, or with a variant that appends the amount (`AggSigAmount`, `AggSigPuzzleAmount`, `AggSigParentAmount`); or assert the amount with `AssertMyAmount` and put it in the signed message; or create a coin with what's left, with an amount that's computed from the asserted one; or allow `unsigned_fee` if every coin that the signature is valid for holds the same amount",
                ));
            }
        }
        if flows.fee_budget_exceeded
            && let Some(srcloc) = cx.db().hir_srcloc(function.body).cloned()
        {
            // Once per entrypoint, at the function body
            if seen_budget.insert((format!("{:?}", srcloc.source.kind), srcloc.span.start))
                && let Some(diagnostic) = cx.report(
                    Lint::UnsignedFee,
                    srcloc,
                    "The analysis step budget ran out before every condition this function outputs was examined, so a signature that doesn't cover the amount that the coin holds may not have been reported — split the function up".to_string(),
                )
            {
                diagnostic.notes.push(Note::new(
                    "Split the function up, or allow `unsigned_fee` if every coin that the function's signatures are valid for holds the same amount",
                ));
            }
        }
    }
}
