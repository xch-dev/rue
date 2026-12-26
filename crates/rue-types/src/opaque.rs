use std::ops::ControlFlow;

use id_arena::Arena;

use crate::{
    Check, FxHashSet, Type, TypeId, TypePath, Walk, extract_pairs_substituted, resolve_refs,
    substitute, walk_leaves,
};

/// Whether a value of the type can have a function anywhere in it, including where the type
/// doesn't say what the value is, such as in `Any` or a generic.
pub fn may_contain_function(arena: &mut Arena<Type>, id: TypeId) -> bool {
    contains_leaf(arena, id, |ty| {
        matches!(
            ty,
            Type::Function(_) | Type::Any | Type::Generic(_) | Type::Unresolved
        )
    })
}

/// Whether the type of any part of a value of the type, that isn't made of other types itself, is
/// one that's looked for.
fn contains_leaf(arena: &mut Arena<Type>, id: TypeId, is_leaf: impl Fn(&Type) -> bool) -> bool {
    walk_value_leaves(arena, id, |_, ty| {
        if is_leaf(ty) {
            ControlFlow::Break(())
        } else {
            ControlFlow::Continue(())
        }
    })
    .is_break()
}

/// Calls `visit` once on the type of each part of a value of the type that isn't made of other types
/// itself, until it breaks. The parameters and return type of a function aren't parts of it.
pub(crate) fn walk_value_leaves(
    arena: &mut Arena<Type>,
    id: TypeId,
    mut visit: impl FnMut(TypeId, &Type) -> ControlFlow<()>,
) -> ControlFlow<()> {
    let mut stack = vec![substitute(arena, id)];
    let mut visited = FxHashSet::default();

    while let Some(id) = stack.pop() {
        if !visited.insert(id) {
            continue;
        }

        match &arena[id] {
            ty @ (Type::Function(_)
            | Type::Any
            | Type::Generic(_)
            | Type::Unresolved
            | Type::Never
            | Type::Atom(_)) => visit(id, ty)?,
            Type::Pair(pair) => stack.extend([pair.rest, pair.first]),
            Type::Union(union) => stack.extend(union.types.iter().rev()),
            Type::Struct(ty) => stack.push(ty.inner),
            Type::Alias(alias) => stack.push(alias.inner),
            &Type::Ref(inner) => stack.push(inner),
            Type::Apply(_) => unreachable!("the type was substituted"),
        }
    }

    ControlFlow::Continue(())
}

/// Whether there's a part of a value of the type that the type doesn't say anything about, since
/// it's `Any` or a generic there.
pub fn contains_opaque_value(arena: &mut Arena<Type>, id: TypeId) -> bool {
    contains_leaf(arena, id, is_opaque_leaf)
}

/// Whether the type says that what's at the path in a value of it can be a function. A type that
/// allows any value there too, such as `(fn() -> Int) | Any`, doesn't say what's done with one. One
/// that couldn't be resolved, which has already been reported, could have said so.
pub fn is_function_at(arena: &mut Arena<Type>, id: TypeId, path: &[TypePath]) -> bool {
    // A type that's recursive in several ways leads back to the same types at each step
    let mut types = FxHashSet::from_iter([substitute(arena, id)]);
    let mut is_opaque = false;

    for step in path {
        if has_any_leaf(arena, &types, |ty| matches!(ty, Type::Unresolved)) {
            return true;
        }

        // Any value can be a pair with a function in it
        is_opaque |= has_any_leaf(arena, &types, is_opaque_leaf);

        types = parts(arena, &types, *step);
    }

    has_any_leaf(arena, &types, |ty| matches!(ty, Type::Unresolved))
        || (!is_opaque
            && !has_any_leaf(arena, &types, is_opaque_leaf)
            && has_any_leaf(arena, &types, |ty| matches!(ty, Type::Function(_))))
}

/// The types that a part of a value can have, given the types that the value can have. They've been
/// substituted already.
fn parts(arena: &Arena<Type>, types: &FxHashSet<TypeId>, step: TypePath) -> FxHashSet<TypeId> {
    types
        .iter()
        .flat_map(|&ty| extract_pairs_substituted(arena, ty))
        .map(|pair| resolve_refs(arena, pair.part(step)))
        .collect()
}

fn is_opaque_leaf(ty: &Type) -> bool {
    matches!(ty, Type::Any | Type::Generic(_))
}

fn has_any_leaf(
    arena: &Arena<Type>,
    types: &FxHashSet<TypeId>,
    is_leaf: impl Fn(&Type) -> bool,
) -> bool {
    types.iter().any(|&ty| has_leaf(arena, ty, &is_leaf))
}

/// Whether the type is one that's looked for, or a union with one in it.
fn has_leaf(arena: &Arena<Type>, id: TypeId, is_leaf: impl Fn(&Type) -> bool) -> bool {
    walk_leaves(arena, id, Walk::Leaves, |_, ty| {
        if is_leaf(ty) {
            ControlFlow::Break(())
        } else {
            ControlFlow::Continue(())
        }
    })
    .is_break()
}

/// Whether the check looks at a part of a value of the type that the type doesn't say anything
/// about, since it's `Any` or a generic there, so the part can be a function. Checking a part
/// that's known to be a function is an error instead (see [`crate::CheckError::FunctionType`]).
pub fn checks_opaque_value(arena: &mut Arena<Type>, id: TypeId, check: &Check) -> bool {
    let types = FxHashSet::from_iter([substitute(arena, id)]);
    checks_opaque_part(arena, &types, check)
}

/// Like [`checks_opaque_value`], for a part that can have any of the types. They're kept in a set,
/// since a type that's recursive in several ways leads back to the same types at each level of the
/// check, and going through each of them separately would double the work at each level.
fn checks_opaque_part(arena: &Arena<Type>, types: &FxHashSet<TypeId>, check: &Check) -> bool {
    match check {
        Check::None | Check::Impossible => false,
        Check::And(checks) | Check::Or(checks) => checks
            .iter()
            .any(|check| checks_opaque_part(arena, types, check)),
        Check::IsAtom { .. } | Check::IsPair { .. } | Check::Atom(_) => is_opaque(arena, types),
        Check::Pair(first, rest) => {
            is_opaque(arena, types)
                || checks_opaque_part(arena, &parts(arena, types, TypePath::First), first)
                || checks_opaque_part(arena, &parts(arena, types, TypePath::Rest), rest)
        }
    }
}

fn is_opaque(arena: &Arena<Type>, types: &FxHashSet<TypeId>) -> bool {
    has_any_leaf(arena, types, |ty| {
        is_opaque_leaf(ty) || matches!(ty, Type::Unresolved)
    })
}

#[cfg(test)]
mod tests {
    use crate::{count_steps, test_types::Db};

    use super::*;

    #[test]
    fn functions_are_found_through_the_type() {
        let mut db = Db::new();
        let (int, nil) = (db.builtins.int, db.builtins.nil);
        let any = db.alloc(Type::Any);
        let function = db.function(&[int], int);
        let generic = db.generic("T");

        // type List<..> = (item, List<..>) | nil;
        let list_of = |db: &mut Db, item| {
            let list = db.declare_alias("List", &[]);
            let pair = db.pair(item, list);
            let inner = db.union(&[pair, nil]);
            db.define(list, inner);
            list
        };
        let ints = list_of(&mut db, int);
        let functions = list_of(&mut db, function);
        let with_ints = db.strukt("A", ints);
        let with_functions = db.strukt("B", functions);

        for ty in [int, nil, ints, with_ints] {
            assert!(!may_contain_function(&mut db.arena, ty), "{}", db.name(ty));
        }

        for ty in [function, generic, any, functions, with_functions] {
            assert!(may_contain_function(&mut db.arena, ty), "{}", db.name(ty));
        }
    }

    #[test]
    fn only_the_parts_that_are_checked_matter() {
        let mut db = Db::new();
        let int = db.builtins.int;
        let any = db.alloc(Type::Any);
        let pair = db.pair(int, any);
        let generic = db.generic("T");
        let generic_pair = db.pair(generic, int);

        let is_atom = Check::IsAtom {
            can_be_truthy: true,
        };
        let first = Check::Pair(Box::new(is_atom.clone()), Box::new(Check::None));
        let rest = Check::Pair(Box::new(Check::None), Box::new(is_atom.clone()));
        let either = Check::Or(vec![first.clone(), rest.clone()]);

        for (ty, check, expected) in [
            (any, &Check::None, false),
            (any, &is_atom, true),
            (any, &first, true),
            (int, &is_atom, false),
            (pair, &is_atom, false),
            (pair, &first, false),
            (pair, &rest, true),
            (pair, &either, true),
            (generic_pair, &first, true),
            (generic_pair, &rest, false),
        ] {
            assert_eq!(
                checks_opaque_value(&mut db.arena, ty, check),
                expected,
                "{} {check:?}",
                db.name(ty)
            );
        }
    }

    #[test]
    fn checks_of_recursive_types_take_few_steps() {
        let mut db = Db::new();
        let (int, bytes, nil) = (db.builtins.int, db.builtins.bytes, db.builtins.nil);
        let any = db.alloc(Type::Any);

        // type Items = (Int, Items) | (Bytes, Items) | end;
        let items_until = |db: &mut Db, end| {
            let items = db.declare_alias("Items", &[]);
            let pairs = [int, bytes].map(|item| db.pair(item, items));
            let inner = db.union(&[pairs[0], pairs[1], end]);
            db.define(items, inner);
            items
        };
        let known = items_until(&mut db, nil);
        let any_pair = db.pair(any, nil);
        let opaque = items_until(&mut db, any_pair);

        let nested = |levels: usize| {
            let is_atom = Check::IsAtom {
                can_be_truthy: true,
            };
            (0..levels).fold(is_atom.clone(), |rest, _| {
                Check::Pair(Box::new(is_atom.clone()), Box::new(rest))
            })
        };

        assert!(checks_opaque_value(&mut db.arena, opaque, &nested(3)));

        let mut steps = |levels| {
            let check = nested(levels);
            let (is_opaque, steps) =
                count_steps(|| checks_opaque_value(&mut db.arena, known, &check));
            assert!(!is_opaque);
            steps
        };

        // The number of ways to get to each level doesn't matter
        let (few, many) = (steps(8), steps(16));
        assert!(many < few * 3, "took {few} steps, then {many}");
    }

    #[test]
    fn functions_are_found_at_a_path() {
        let mut db = Db::new();
        let (int, bytes32, nil) = (db.builtins.int, db.builtins.bytes32, db.builtins.nil);
        let any = db.alloc(Type::Any);
        let function = db.function(&[int], int);

        // type Items = (Int, Items) | (Bytes32, Items) | (fn(a: Int) -> Int, Items) | nil;
        let items = db.declare_alias("Items", &[]);
        let pairs = [int, bytes32, function].map(|item| db.pair(item, items));
        let inner = db.union(&[pairs[0], pairs[1], pairs[2], nil]);
        db.define(items, inner);

        // The number of ways to get to an item doesn't matter
        let mut path = vec![TypePath::Rest; 32];
        assert!(!is_function_at(&mut db.arena, items, &path));
        path.push(TypePath::First);
        assert!(is_function_at(&mut db.arena, items, &path));

        let pair = db.pair(function, any);
        assert!(is_function_at(&mut db.arena, pair, &[TypePath::First]));
        assert!(!is_function_at(&mut db.arena, pair, &[TypePath::Rest]));
        assert!(!is_function_at(&mut db.arena, any, &[]));
        let either = db.union(&[function, pair]);
        assert!(!is_function_at(&mut db.arena, either, &[TypePath::Rest]));

        // A type that also allows any value doesn't say what's done with a function
        let generic = db.generic("T");
        let int_pair = db.pair(function, int);
        let any_pair = db.pair(any, nil);
        for (types, path) in [
            ([function, any], &[][..]),
            ([function, generic], &[]),
            ([int_pair, any_pair], &[TypePath::First]),
            ([int_pair, any], &[TypePath::First]),
        ] {
            let ty = db.union(&types);
            assert!(!is_function_at(&mut db.arena, ty, path), "{}", db.name(ty));
        }
        let or_int = db.union(&[function, int]);
        assert!(is_function_at(&mut db.arena, or_int, &[]));

        // It isn't known what a type that's already been reported would have said
        let unresolved = db.builtins.unresolved;
        assert!(is_function_at(&mut db.arena, unresolved, &[]));
        assert!(is_function_at(&mut db.arena, unresolved, &[TypePath::Rest]));
        assert!(!contains_opaque_value(&mut db.arena, unresolved));
        assert!(contains_opaque_value(&mut db.arena, pair));
        assert!(!contains_opaque_value(&mut db.arena, items));
    }
}
