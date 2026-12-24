use std::ops::ControlFlow;

use id_arena::Arena;

use crate::{Check, FxHashSet, Type, TypeId, Walk, extract_pairs, substitute, walk_leaves};

/// Whether a value of the type can have a function anywhere in it, including where the type
/// doesn't say what the value is, such as in `Any` or a generic.
pub fn may_contain_function(arena: &mut Arena<Type>, id: TypeId) -> bool {
    let mut stack = vec![substitute(arena, id)];
    let mut visited = FxHashSet::default();

    while let Some(id) = stack.pop() {
        if !visited.insert(id) {
            continue;
        }

        match &arena[id] {
            Type::Function(_) | Type::Any | Type::Generic(_) | Type::Unresolved => return true,
            Type::Never | Type::Atom(_) => {}
            Type::Pair(pair) => stack.extend([pair.first, pair.rest]),
            Type::Union(union) => stack.extend(&union.types),
            Type::Struct(ty) => stack.push(ty.inner),
            Type::Alias(alias) => stack.push(alias.inner),
            &Type::Ref(inner) => stack.push(inner),
            Type::Apply(_) => unreachable!("the type was substituted"),
        }
    }

    false
}

/// Whether the check looks at a part of a value of the type that the type doesn't say anything
/// about, since it's `Any` or a generic there, so the part can be a function. Checking a part
/// that's known to be a function is an error instead (see [`crate::CheckError::FunctionType`]).
pub fn checks_opaque_value(arena: &mut Arena<Type>, id: TypeId, check: &Check) -> bool {
    match check {
        Check::None | Check::Impossible => false,
        Check::And(checks) | Check::Or(checks) => checks
            .iter()
            .any(|check| checks_opaque_value(arena, id, check)),
        Check::IsAtom { .. } | Check::IsPair { .. } | Check::Atom(_) => is_opaque(arena, id),
        Check::Pair(first, rest) => {
            is_opaque(arena, id)
                || extract_pairs(arena, id, false).into_iter().any(|pair| {
                    checks_opaque_value(arena, pair.first, first)
                        || checks_opaque_value(arena, pair.rest, rest)
                })
        }
    }
}

fn is_opaque(arena: &mut Arena<Type>, id: TypeId) -> bool {
    let id = substitute(arena, id);

    walk_leaves(arena, id, Walk::Leaves, |_, ty| match ty {
        Type::Any | Type::Generic(_) | Type::Unresolved => ControlFlow::Break(()),
        _ => ControlFlow::Continue(()),
    })
    .is_break()
}
