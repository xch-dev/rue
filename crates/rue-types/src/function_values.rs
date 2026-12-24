use id_arena::Arena;

use crate::{FxHashSet, Type, TypeId, substitute};

/// What can be a function in a value of a type.
#[derive(Debug, Default, Clone, PartialEq, Eq)]
pub struct FunctionValues {
    /// Whether the type says that a value somewhere in it is a function.
    pub has_function: bool,
    /// The generics of the values in it, which can be instantiated as functions. The ones that are
    /// only in the signature of a function in it aren't values in it.
    pub generics: Vec<TypeId>,
}

/// Finds what can be a function anywhere in a value of the type.
pub fn function_values(arena: &mut Arena<Type>, id: TypeId) -> FunctionValues {
    let mut values = FunctionValues::default();
    let mut stack = vec![substitute(arena, id)];
    let mut visited = FxHashSet::default();

    while let Some(id) = stack.pop() {
        if !visited.insert(id) {
            continue;
        }

        match &arena[id] {
            Type::Function(_) => values.has_function = true,
            Type::Generic(_) => values.generics.push(id),
            Type::Unresolved | Type::Never | Type::Any | Type::Atom(_) => {}
            Type::Pair(pair) => stack.extend([pair.rest, pair.first]),
            Type::Union(union) => stack.extend(union.types.iter().rev()),
            Type::Struct(ty) => stack.push(ty.inner),
            Type::Alias(alias) => stack.push(alias.inner),
            &Type::Ref(inner) => stack.push(inner),
            Type::Apply(_) => unreachable!("the type was substituted"),
        }
    }

    values
}
