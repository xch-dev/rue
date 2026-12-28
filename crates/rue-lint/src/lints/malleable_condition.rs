//! `malleable_condition`: solution data that flows into an output condition no signature covers
//! and no assertion pins to the coin.
//!
//! A puzzle's solution is chosen by whoever spends the coin, but a spend is often relayed, and a
//! relayer can change parts of the solution before it is included if nothing binds those parts.
//! Data from an unmarked (`#[curried]`-less) parameter of an entrypoint that flows into the
//! field of an output condition is **bound** when changing it would fail the spend: a signature
//! covers it (it feeds the `message` of an `AggSig*` condition), or an assertion pins it to the
//! coin (it feeds a field of an `AssertMy*` condition, which forces the value to equal the
//! coin's actual property). Bound data is bound everywhere it appears, so a value that feeds an
//! `AggSigMe` message and a `CreateCoin` puzzle hash is covered in both. Anything else is
//! **malleable**: a relayer can change it and the spend still succeeds, with different effects —
//! the classic case is an unsigned `CreateCoin` amount, which a relayer can redirect to a coin
//! they control. A fee that the solution chooses is the same case: its amount is in a
//! `ReserveFee`, in what's subtracted from a `CreateCoin`, or in both. The other half of a fee,
//! a signature that doesn't cover the amount that the coin holds, is the `unsigned_fee` lint's.
//!
//! The analysis ([`rue_hir::malleable_conditions`]) tracks solution data through expressions,
//! bindings, casts, field accesses, calls to functions whose bodies are visible and the standard
//! library, into the fields of the conditions the entrypoint returns, and reports each malleable
//! field with the path from the parameter to the value. The entrypoints are the functions the
//! solution's arguments bind to, the same ones `unchecked_shape` checks: any file's `main` and
//! the main file's exports, with re-exports resolved, and exported constants that name a
//! function followed to it. Tests are excluded.
//!
//! Known limits (see the analysis's module docs for the full list): data flow only, not control
//! flow — which conditions a solution value *selects* isn't tracked; conditions passed through
//! from an inner puzzle or the solution as a whole are reported by the `passthrough_conditions`
//! lint, not here; recursive calls are cut where the function is already being walked, and the
//! arguments' solution data is reported as reaching the output through an unexamined recursive
//! call; values from calls the analysis can't see into are reported as unknown rather than
//! treated as clean; time and height assertions (`AssertSecondsRelative` and friends) are
//! reported like any other field, though changing them usually fails the spend rather than
//! redirecting value; assertions about other spends (`AssertCoinAnnouncement`,
//! `AssertPuzzleAnnouncement`, `AssertConcurrentSpend`, `AssertConcurrentPuzzle`,
//! `ReceiveMessage`) are neither reported nor treated as binding here — the
//! `unbound_announcement` lint examines the first four; a
//! struct spread in a condition initializer is reported as the field `(spread)`; a finding
//! inside a standard-library body is reported at the user code that reached it; the same finding
//! arising once per entrypoint that shares a helper is reported once; a compiler-generated
//! `for` loop's deeper iterations are covered by induction when the body binds what it uses,
//! and reported as unexamined when they aren't; a fold that hands its result so far to a helper
//! function which gathers it in an accumulator of its own (`onto(cs.rest, [cs.first,
//! ...so_far])`) isn't known to keep what the iterations before built, so what its body signs is
//! reported as unsigned, next to the helper's recursive call (a helper that passes the result on
//! as it is, or a signature over the whole list outside of the fold, isn't); and the analysis
//! stops after a step budget and says so, rather than returning partial results silently.

use std::collections::HashSet;

use rue_diagnostic::{Lint, Note};

use crate::{LintContext, LintInput};

pub(crate) const LINTS: &[Lint] = &[Lint::MalleableCondition];

pub(crate) fn check(cx: &mut LintContext<'_>, input: &LintInput<'_>) {
    if !cx.is_enabled(Lint::MalleableCondition) {
        return;
    }

    // The functions the solution's arguments bind to, resolved the same way `unchecked_shape`
    // resolves them (see `solution_functions`). Skip entrypoints where the lint is allowed: the
    // analysis is the expensive part, and nothing it finds there would be reported.
    let functions = super::solution::solution_functions(cx, input);
    let functions: Vec<_> = functions
        .into_iter()
        .filter(|(_, function)| {
            cx.db()
                .hir_srcloc(function.body)
                .is_none_or(|srcloc| cx.is_enabled_at(Lint::MalleableCondition, srcloc))
        })
        .collect();

    // The same finding can arise once per entrypoint that shares a helper, at the same location
    // in the helper: report it once. The source kind is part of the key — two files can share a
    // span start — and so is the parameter name, so distinct solution values at the same site
    // are all reported.
    let mut seen: HashSet<(String, usize, String, String, String, Vec<String>)> = HashSet::new();
    for (symbol, _) in functions {
        for finding in input.solution_flows(cx.db_mut(), symbol).malleable.clone() {
            // A destructured parameter, such as `(a, b): (Int, Int)`, has no name of its own
            let name = super::solution::parameter_name(cx.db(), finding.parameter)
                .unwrap_or_else(|| "(destructured parameter)".to_string());
            // Known limitation: two distinct destructured parameters that reach the same site by
            // the same path share the fallback name above, so they merge into one warning
            // (fail-closed: the site is still reported, just under-counted).
            if !seen.insert((
                format!("{:?}", finding.srcloc.source.kind),
                finding.srcloc.span.start,
                name.clone(),
                finding.condition.clone(),
                finding.field.clone(),
                finding.path.clone(),
            )) {
                continue;
            }
            // The subject is the parameter itself, or the path to the value within it
            let subject = if finding.path.is_empty() {
                name.clone()
            } else {
                format!("{name}.{}", finding.path.join("."))
            };
            let message = if finding.field == "(budget exceeded)" {
                format!(
                    "`{subject}` comes from the solution, but the analysis step budget ran out before its flows were fully examined, so this warning may be incomplete — split the function up, or allow `malleable_condition` if whoever provides the solution is trusted to choose this value"
                )
            } else if finding.field == "(recursive call)" {
                format!(
                    "`{subject}` comes from the solution and is passed to a recursive call to {}, whose deeper iterations this analysis does not examine, so it may reach an output condition that no trusted signature covers and no assertion pins to the coin",
                    finding.condition
                )
            } else if finding.field == "(opaque call)" {
                format!(
                    "`{subject}` comes from the solution and is passed to a call this analysis cannot see into (an if-selected or computed callee), so it may reach an output condition that no trusted signature covers and no assertion pins to the coin"
                )
            } else {
                // The harm is spelled out for an amount, where it's redirecting value, and for
                // the amount of a fee; for other fields the generic wording applies.
                let harm = if finding.field == "amount" && finding.condition == "ReserveFee" {
                    " — for a fee, lowering what the spend reserves, so that a spend that's added to it can take what was left for the fee"
                } else if finding.field == "amount" {
                    " — for an amount, redirecting value to a coin they control"
                } else {
                    ""
                };
                format!(
                    "`{subject}` comes from the solution and flows into the `{}` field of {} `{}` condition, which no trusted signature covers and no assertion pins to the coin, so a relayer can change it and the spend still succeeds{harm}",
                    finding.field,
                    if finding.condition.starts_with('A') {
                        "an"
                    } else {
                        "a"
                    },
                    finding.condition
                )
            };
            if let Some(diagnostic) = cx.report(Lint::MalleableCondition, finding.srcloc, message) {
                diagnostic.notes.push(Note::new(
                    "Mark the parameter `#[curried]` if the value is fixed when the coin is created (the marker only documents this; actually currying the value is what fixes it), cover it with a signature by feeding it to the `message` of an `AggSig*` condition, pin it to the coin with an assertion such as `AssertMyAmount`, or allow `malleable_condition` if whoever provides the solution is trusted to choose this value",
                ));
            }
        }
    }
}
