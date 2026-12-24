use id_arena::Arena;

use crate::{FxHashSet, Type, TypeId, substitute};

/// Whether a value of the type can have a function somewhere in it that the type says is one, or
/// a generic, which can be instantiated as one.
pub fn contains_function_or_generic(arena: &mut Arena<Type>, id: TypeId) -> bool {
    let mut stack = vec![substitute(arena, id)];
    let mut visited = FxHashSet::default();

    while let Some(id) = stack.pop() {
        if !visited.insert(id) {
            continue;
        }

        match &arena[id] {
            Type::Function(_) | Type::Generic(_) => return true,
            Type::Unresolved | Type::Never | Type::Any | Type::Atom(_) => {}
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
