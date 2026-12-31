//! `unbound_announcement`: an announcement, or another coin's spend, asserted without binding it
//! to a coin id or puzzle hash that whoever provides the solution can't choose.
//!
//! An announcement's id is `sha256(announcer + message)`, where the announcer is the id of the
//! coin that makes it (`AssertCoinAnnouncement`) or that coin's puzzle hash
//! (`AssertPuzzleAnnouncement`). Announcements are shared by every spend in the block, so an
//! assertion says only as much as its id does. Each of the two parts is **bound** when it holds
//! something that whoever provides the solution can't choose: a `#[curried]` value, or solution
//! data that an `AssertMy*` condition pins to this coin or a trusted signature covers (the same
//! rule as `malleable_condition`). A part with no solution data in it at all is fixed by the
//! puzzle, which is bound too. A part that's built **from the solution alone** is reported:
//!
//! - the **announcer**: whoever provides the solution points the assertion at a coin of their
//!   own that makes the announcement, so it checks nothing;
//! - the **message**: nothing ties the announcement to this coin, so the same one also satisfies
//!   another spend that asserts it (replay), and whoever provides the solution picks which of the
//!   announcer's announcements counts;
//! - the **id**, when both are, or when it isn't written as a hash of the two (such as an id
//!   that's read straight from the solution) and all of it is.
//!
//! `AssertConcurrentSpend` and `AssertConcurrentPuzzle` name a coin id or a puzzle hash without a
//! message, and are reported by the announcer's rule.
//!
//! The analysis ([`rue_hir::solution_flows`]) shares one walk with `malleable_condition` and
//! `passthrough_conditions`. Conditions are recognized by opcode, and the announcer is what's
//! hashed first: the first operand of the concatenation that `sha256` is given, found through
//! bindings, constants, casts, arguments and visible functions.
//!
//! Known limits (see the analysis's module docs for the full list): an id that holds no solution
//! data is never reported, though one that's the same for every coin of the puzzle is satisfied
//! for all of them by a single announcement; one `#[curried]` or pinned value anywhere in a part
//! binds all of it; a part that an opaque call returns is bound if the callee or an argument is;
//! an id that isn't a visible `sha256` of a concatenation is judged as a whole; what the first
//! operand is isn't checked to be 32 bytes; `ReceiveMessage` isn't examined; checks inside of the
//! program (`assert tree_hash(puzzle) == HASH`) don't bind; and a coin id that's computed with
//! `sha256` instead of `coinid` isn't pinned by an `AssertMyCoinId`.

use std::collections::HashSet;

use rue_diagnostic::{Lint, Note};
use rue_hir::{SymbolId, UnboundAnnouncement, UnboundPart};

use crate::{LintContext, LintInput};

pub(crate) const LINTS: &[Lint] = &[Lint::UnboundAnnouncement];

pub(crate) fn check(cx: &mut LintContext<'_>, input: &LintInput<'_>) {
    if !cx.is_enabled(Lint::UnboundAnnouncement) {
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
                .is_none_or(|srcloc| cx.is_enabled_at(Lint::UnboundAnnouncement, srcloc))
        })
        .collect();

    // The same finding can arise once per entrypoint that shares a helper, at the same location
    // in the helper: report it once.
    let mut seen: HashSet<(String, usize, UnboundPart, Vec<String>)> = HashSet::new();
    let mut seen_budget: HashSet<(String, usize)> = HashSet::new();
    for (symbol, function) in functions {
        let flows = input.solution_flows(cx.db_mut(), symbol);
        for finding in &flows.unbound {
            let subjects: Vec<String> = finding
                .flows
                .iter()
                .map(|(parameter, path)| subject(cx.db(), *parameter, path))
                .collect();
            if !seen.insert((
                format!("{:?}", finding.srcloc.source.kind),
                finding.srcloc.span.start,
                finding.part,
                subjects.clone(),
            )) {
                continue;
            }
            let (message, note) = message(finding, &subjects);
            if let Some(diagnostic) =
                cx.report(Lint::UnboundAnnouncement, finding.srcloc.clone(), message)
            {
                diagnostic.notes.push(Note::new(note));
            }
        }
        if flows.budget_exceeded
            && let Some(srcloc) = cx.db().hir_srcloc(function.body).cloned()
        {
            // Once per entrypoint, at the function body
            if seen_budget.insert((format!("{:?}", srcloc.source.kind), srcloc.span.start))
                && let Some(diagnostic) = cx.report(
                    Lint::UnboundAnnouncement,
                    srcloc,
                    "The analysis step budget ran out before every condition this function outputs was examined, so assertions about other spends that aren't bound may not have been reported — split the function up".to_string(),
                )
            {
                diagnostic.notes.push(Note::new(
                    "Split the function up, or allow `unbound_announcement` if whoever provides the solution is trusted to choose what these conditions assert",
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

/// The message and note for a finding. Conditions are recognized by opcode, so the opcode says
/// whether a coin id or a puzzle hash is asserted, whatever the variant is named.
fn message(finding: &UnboundAnnouncement, subjects: &[String]) -> (String, String) {
    const ANNOUNCER_NOTE: &str = "Mark the parameters `#[curried]` if they are fixed when the coin is created (the marker only documents this; actually currying the values is what fixes them), build the coin id or puzzle hash from a `#[curried]` value or from one that an `AssertMy*` condition pins, or allow `unbound_announcement` if any coin may satisfy this assertion";
    const MESSAGE_NOTE: &str = "Put a value in the message that is pinned to this coin, such as the coin id that an `AssertMyCoinId` condition asserts, mark the parameters `#[curried]` if they are fixed when the coin is created, or allow `unbound_announcement` if the announcer vouches for this message for every spend that asserts it";
    let condition = &finding.condition;
    let from = listed(subjects);
    // `AssertCoinAnnouncement` and `AssertConcurrentSpend` name a coin, the other two a puzzle hash
    let coin = finding.opcode == 61 || finding.opcode == 64;
    match finding.part {
        UnboundPart::Announcer => {
            let announcer = if coin { "coin" } else { "puzzle hash" };
            (
                format!(
                    "The {announcer} that this `{condition}` expects the announcement from is built from the solution alone ({from}): nothing in it is `#[curried]`, pinned to this coin or covered by a trusted signature, so whoever provides the solution can point it at a coin of their own that makes the announcement, and the assertion checks nothing"
                ),
                ANNOUNCER_NOTE.to_string(),
            )
        }
        UnboundPart::Message => (
            format!(
                "The message that this `{condition}` expects is built from the solution alone ({from}): nothing in it is `#[curried]`, pinned to this coin or covered by a trusted signature, so the same announcement also satisfies another spend that asserts it (replay), and whoever provides the solution picks which of the announcer's announcements counts"
            ),
            MESSAGE_NOTE.to_string(),
        ),
        UnboundPart::Id => (
            format!(
                "The announcement that this `{condition}` expects is built from the solution alone ({from}): its id isn't bound to a coin id or puzzle hash that whoever provides the solution can't choose, so an announcement they make themselves satisfies it"
            ),
            ANNOUNCER_NOTE.to_string(),
        ),
        UnboundPart::Spend => {
            let spent = if coin {
                "coin that this `{}` expects to be spent"
            } else {
                "puzzle hash that this `{}` expects a spent coin to have"
            }
            .replace("{}", condition);
            (
                format!(
                    "The {spent} is built from the solution alone ({from}): nothing in it is `#[curried]`, pinned to this coin or covered by a trusted signature, so whoever provides the solution can name a coin of their own, and the assertion checks nothing"
                ),
                ANNOUNCER_NOTE.to_string(),
            )
        }
    }
}
