use id_arena::Arena;

use crate::{DebugTags, Lir, LirId, is_below, optimize::same_value, stack::grow_stack};

/// How many nodes of a value are looked at to find out whether it reads into the value that a
/// check guards (see [`fails_on_atom`]), which bounds the work for each check.
const MAX_IMPLIED_GUARD_SIZE: usize = 256;

/// Drops each check whose failure is implied by the value after it (see [`remaining_check`]).
///
/// This runs once the rest of the optimizer is done, and nothing is rewritten after it. The other
/// rewrites rely on a value having its type, which a check like `assert value is (Any, Any)` is
/// what makes true: `(c (f x) (r x))` is `x` if `x` is a pair. Without the check in front of them,
/// `(c 4 6)` from two checked reads of a pair at path 2 would become `2`, which doesn't fail for
/// an atom.
///
/// The nodes that are rebuilt around a dropped check keep the tags of the nodes they replace.
pub fn drop_implied_guards(
    arena: &mut Arena<Lir>,
    lir: LirId,
    tags: &mut Option<&mut DebugTags>,
) -> LirId {
    let result = grow_stack(|| drop_implied_guards_step(arena, lir, tags));
    inherit(tags, lir, result);
    result
}

fn drop_implied_guards_step(
    arena: &mut Arena<Lir>,
    lir: LirId,
    tags: &mut Option<&mut DebugTags>,
) -> LirId {
    let mut changed = false;
    let mut node = arena[lir].clone().map_children(|child| {
        let rebuilt = drop_implied_guards(arena, child, tags);
        changed |= rebuilt != child;
        rebuilt
    });

    // An inline `if` evaluates the raise either way, so its check can't be dropped
    if let Lir::If(condition, then, otherwise, false) = &mut node
        && matches!(&arena[*otherwise], Lir::Raise(args) if args.is_empty())
    {
        let Some(rest) = remaining_check(arena, *condition, *then) else {
            return *then;
        };

        if rest != *condition {
            inherit(tags, *condition, rest);
            *condition = rest;
            changed = true;
        }
    }

    if changed { arena.alloc(node) } else { lir }
}

fn inherit(tags: &mut Option<&mut DebugTags>, from: LirId, to: LirId) {
    if from != to
        && let Some(tags) = tags
    {
        tags.inherit(from, to);
    }
}

/// What's left of the check of `(a (i x (q . B) (q 8)) 1)`, or `None` if `B` implies all of it.
/// `B` implies `x` if it fails whenever `x` is nil, and `(l x)` if it fails whenever `x` is an
/// atom, which both hold when every way through `B` reads into `x` (see [`fails_on_atom`]), as
/// the fields of a struct are read after `assert value is Struct`. A list that ends in an atom
/// other than nil fails the same way, since the check passes for it and reading into the atom
/// fails. A check that's `all` of several, as checks in a row are merged into (see
/// `merge_checks`), drops the ones that are implied, since `B` is still only reached if the rest
/// pass. Evaluating `x` can fail too, but then `B` fails as well: every way through it evaluates
/// `x`, reads a path below it, or raises.
///
/// This changes which failure is raised, but not whether the program fails, and a release build
/// has nothing to tell one failure from another: CLVM has no side effects, and the cost of a spend
/// that fails doesn't matter. The raise of a debug build has a message, so it's kept there.
fn remaining_check(arena: &mut Arena<Lir>, condition: LirId, then: LirId) -> Option<LirId> {
    let implied = |check: LirId| {
        let guarded = match arena[check] {
            Lir::Listp(value) => value,
            _ => check,
        };

        let mut budget = MAX_IMPLIED_GUARD_SIZE;
        fails_on_atom(arena, then, guarded, &mut budget)
    };

    let mut checks = match &arena[condition] {
        Lir::All(checks) => checks.clone(),
        _ => vec![condition],
    };

    let count = checks.len();
    checks.retain(|&check| !implied(check));

    match checks.as_slice() {
        _ if checks.len() == count => Some(condition),
        [] => None,
        // `all` of one value has its truthiness, which is all that an `if` looks at
        [only] => Some(*only),
        _ => Some(arena.alloc(Lir::All(checks))),
    }
}

/// Whether evaluating the value always fails if the guarded value is an atom: on every way
/// through it, it evaluates `(f x)` or `(r x)`, a path below `x` if `x` is a path, or a raise.
/// Every operand of an operator is evaluated, and so are the condition of an `if` and, if it's
/// inline, both of its branches. A quoted value isn't evaluated, and neither is the program that
/// a run evaluates, which reads from the environment it's run with. This is conservative, so it
/// can return `false` for a value that fails.
fn fails_on_atom(arena: &Arena<Lir>, value: LirId, guarded: LirId, budget: &mut usize) -> bool {
    let Some(rest) = budget.checked_sub(1) else {
        return false;
    };
    *budget = rest;

    let mut fails = |value: LirId| grow_stack(|| fails_on_atom(arena, value, guarded, budget));

    match &arena[value] {
        Lir::Path(path) => matches!(&arena[guarded], Lir::Path(guarded) if is_below(path, guarded)),
        Lir::Atom(_) | Lir::Value(_) | Lir::Quote(_) => false,
        Lir::Raise(_) => true,
        Lir::First(inner) | Lir::Rest(inner) => same_value(arena, *inner, guarded) || fails(*inner),
        Lir::If(condition, then, otherwise, false) => {
            fails(*condition) || (fails(*then) && fails(*otherwise))
        }
        // The captures are evaluated to build the closure, and the function is quoted code
        Lir::Closure(_, captures, _) => captures.iter().copied().any(fails),
        node @ (Lir::If(_, _, _, true)
        | Lir::Keccak256Verify(..)
        | Lir::Op(..)
        | Lir::DebugPrint(..)) => node.children().any(fails),
        // Every operand of an operator is evaluated. A node that isn't generated as a call to its
        // operator might not evaluate all of its children, so it has to be listed above
        node => node.operator().is_some() && node.children().any(fails),
    }
}
