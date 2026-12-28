use id_arena::Arena;

use crate::{Type, TypeId, substitute, walk_parts};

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

    let id = substitute(arena, id);

    walk_parts(arena, id, |id, ty| {
        match ty {
            Type::Function(_) => values.has_function = true,
            Type::Generic(_) => values.generics.push(id),
            _ => {}
        }

        // Keeps going, since every generic is wanted
        false
    });

    values
}
