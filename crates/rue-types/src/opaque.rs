use std::{hash::Hash, ops::ControlFlow};

use id_arena::Arena;

use crate::{
    BuiltinTypes, Check, Comparison, FunctionType, FxHashMap, FxHashSet, Type, TypeId, TypePath,
    Walk, check, compare, extract_functions_substituted, extract_pairs_substituted, for_each_leaf,
    resolve_refs, substitute, union_of_parts, walk_leaves,
};

/// A step on the way to something in a value.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum PathStep {
    /// A part of a pair.
    Part(TypePath),
    /// The rest of a pair any number of times, including none, which leads to any item of a list.
    Rests,
}

impl From<TypePath> for PathStep {
    fn from(path: TypePath) -> Self {
        Self::Part(path)
    }
}

/// Whether a value of the type can have a function anywhere in it, including where the type
/// doesn't say what the value is, such as in `Any` or a generic.
pub fn may_contain_function(arena: &mut Arena<Type>, builtins: &BuiltinTypes, id: TypeId) -> bool {
    let id = substitute(arena, id);
    can_be_function(arena, &[id], true) || can_be_opaque(arena, builtins, &[id], true)
}

/// Goes through the types that each part of a value of the type can have, and what they're made
/// of, until one is found that's looked for. The type has been substituted already. The parameters
/// and return type of a function aren't parts of it.
pub(crate) fn walk_parts(
    arena: &Arena<Type>,
    id: TypeId,
    mut is_found: impl FnMut(TypeId, &Type) -> bool,
) -> bool {
    let mut stack = vec![id];
    let mut visited = FxHashSet::default();

    while let Some(id) = stack.pop() {
        if !visited.insert(id) {
            continue;
        }

        match &arena[id] {
            ty if is_found(id, ty) => return true,
            Type::Function(_)
            | Type::Any
            | Type::Generic(_)
            | Type::Unresolved
            | Type::Never
            | Type::Atom(_) => {}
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

/// Whether there's a part of what's at the path in a value of the type that the type doesn't say
/// anything about, since it allows any value there. The type has been substituted, and the variants
/// are the same as for [`is_function_at`].
pub fn contains_opaque_value(
    arena: &mut Arena<Type>,
    builtins: &BuiltinTypes,
    id: TypeId,
    path: &[PathStep],
    is_other_variant: &dyn Fn(usize, TypeId) -> bool,
) -> bool {
    let Some((types, is_opaque)) = types_at(arena, builtins, id, path, is_other_variant) else {
        return false;
    };

    let types: Vec<TypeId> = types.into_iter().collect();
    is_opaque || can_be_opaque(arena, builtins, &types, true)
}

/// Whether the type says that what's at the path in a value of it can be a function. A type that
/// allows any value there too, such as `(fn() -> Int) | Any`, doesn't say what's done with one. One
/// that couldn't be resolved, which has already been reported, could have said so. The type has been
/// substituted.
///
/// If it's known which variant of an enum the value is after some of the steps, the structs that
/// `is_other_variant` returns true for there, which are looked up by their semantic type, aren't
/// what it is.
pub fn is_function_at(
    arena: &mut Arena<Type>,
    builtins: &BuiltinTypes,
    id: TypeId,
    path: &[PathStep],
    is_other_variant: &dyn Fn(usize, TypeId) -> bool,
) -> bool {
    match types_at(arena, builtins, id, path, is_other_variant) {
        Some((types, is_opaque)) => {
            !is_opaque && has_any_leaf(arena, &types, |ty| matches!(ty, Type::Function(_)))
        }
        None => true,
    }
}

/// The types that what's at the path in a value of the type can have, and whether it's allowed to
/// be any value too, unless one of the types on the way there couldn't be resolved.
fn types_at(
    arena: &mut Arena<Type>,
    builtins: &BuiltinTypes,
    id: TypeId,
    path: &[PathStep],
    is_other_variant: &dyn Fn(usize, TypeId) -> bool,
) -> Option<(FxHashSet<TypeId>, bool)> {
    // A type that's recursive in several ways leads back to the same types at each step
    let mut types = FxHashSet::from_iter([id]);
    let mut is_opaque = false;

    for depth in 0..=path.len() {
        types = without_structs(arena, &types, |semantic| is_other_variant(depth, semantic));

        if has_any_leaf(arena, &types, |ty| matches!(ty, Type::Unresolved)) {
            return None;
        }

        // Any value can be a pair with anything in it
        is_opaque = is_opaque || allows_any_value(arena, builtins, &types);

        if let Some(&step) = path.get(depth) {
            types = follow(types, step, |types, step| parts(arena, types, step));
        }
    }

    Some((types, is_opaque))
}

/// The types that a value can have, given the ones that it isn't. Unions are replaced with their
/// members if any of them are left out.
fn without_structs(
    arena: &Arena<Type>,
    types: &FxHashSet<TypeId>,
    is_left_out: impl Fn(TypeId) -> bool,
) -> FxHashSet<TypeId> {
    let mut kept = FxHashSet::default();
    let mut has_left_out = false;

    for &ty in types {
        for_each_leaf(arena, ty, Walk::ToStructs, |id, ty| match ty {
            Type::Struct(ty) if is_left_out(ty.semantic) => has_left_out = true,
            _ => {
                kept.insert(id);
            }
        });
    }

    if has_left_out { kept } else { types.clone() }
}

/// Whether a value that can have any of the types can be any value: one of them is `Any` or a
/// generic, or the ones that aren't functions spell out every value together, such as `Tree` in
/// `type Tree = Bytes | (Tree, Tree)`.
fn allows_any_value(
    arena: &mut Arena<Type>,
    builtins: &BuiltinTypes,
    types: &FxHashSet<TypeId>,
) -> bool {
    let mut has_opaque = false;
    let mut has_atom = false;
    let mut has_pair = false;
    let mut leaves = Vec::new();

    for &ty in types {
        for_each_leaf(arena, ty, Walk::Leaves, |id, ty| {
            has_opaque |= is_opaque_leaf(ty);
            has_atom |= matches!(ty, Type::Atom(_));
            has_pair |= matches!(ty, Type::Pair(_));

            if !matches!(ty, Type::Function(_)) {
                leaves.push(id);
            }
        });
    }

    if has_opaque || !has_atom || !has_pair {
        return has_opaque;
    }

    // Which atoms they are doesn't matter, as long as they can be any atom
    leaves.sort_unstable();
    let union = union_of_parts(arena, leaves);
    compare(arena, builtins, builtins.recursive_any, union) <= Comparison::Cast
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

/// The types that what's at the path in a value can have, given the types that the value can have,
/// which have been substituted.
pub fn types_at_path(arena: &Arena<Type>, types: &[TypeId], path: &[PathStep]) -> Vec<TypeId> {
    let types = types.iter().copied().collect();
    let types = path
        .iter()
        .fold(types, |types, &step| part_types(arena, types, step));

    let mut types: Vec<TypeId> = types.into_iter().collect();
    types.sort_unstable();
    types
}

/// Like [`types_at_path`], for one step. A part of a value that can be anything can be anything
/// too.
fn part_types(arena: &Arena<Type>, types: FxHashSet<TypeId>, step: PathStep) -> FxHashSet<TypeId> {
    follow(types, step, |types, step| {
        let mut parts = parts(arena, types, step);

        for &ty in types {
            for_each_leaf(arena, ty, Walk::Leaves, |id, ty| {
                if is_opaque_leaf(ty) {
                    parts.insert(id);
                }
            });
        }

        parts
    })
}

/// What the step leads to, given what each part leads to.
fn follow<T: Copy + Eq + Hash>(
    items: FxHashSet<T>,
    step: PathStep,
    parts: impl Fn(&FxHashSet<T>, TypePath) -> FxHashSet<T>,
) -> FxHashSet<T> {
    match step {
        PathStep::Part(step) => parts(&items, step),
        PathStep::Rests => {
            let mut all = items.clone();
            let mut added = items;

            while !added.is_empty() {
                added = parts(&added, TypePath::Rest);
                added.retain(|&item| all.insert(item));
            }

            all
        }
    }
}

/// The types of the functions that a value can be, or have anywhere in it, given the types that the
/// value can have, which have been substituted.
pub fn function_types(
    arena: &Arena<Type>,
    types: &[TypeId],
    is_anywhere: bool,
) -> Vec<FunctionType> {
    if !is_anywhere {
        return types
            .iter()
            .flat_map(|&ty| extract_functions_substituted(arena, ty))
            .collect();
    }

    let mut functions = Vec::new();

    for &ty in types {
        walk_parts(arena, ty, |_, ty| {
            if let Type::Function(function) = ty {
                functions.push(function.clone());
            }

            false
        });
    }

    functions
}

/// Where a function is in a value.
#[derive(Debug, Clone, Copy)]
pub struct FunctionPosition<'a> {
    pub path: &'a [PathStep],
    /// Whether it could be anywhere in what's at the path.
    pub is_anywhere: bool,
    /// The semantic types of the structs that it's in, and how much of the path leads to each.
    pub structs: &'a [(usize, TypeId)],
}

/// Whether a value with the semantic type of a struct can have any of the types, for the ones that
/// have been checked. Each check makes a copy of the types.
#[derive(Debug, Default)]
pub struct StructChecks(FxHashMap<(TypeId, Vec<TypeId>), bool>);

impl StructChecks {
    fn can_be(
        &mut self,
        arena: &mut Arena<Type>,
        builtins: &BuiltinTypes,
        semantic: TypeId,
        types: Vec<TypeId>,
    ) -> bool {
        *self
            .0
            .entry((semantic, types))
            .or_insert_with_key(|(semantic, types)| can_be(arena, builtins, *semantic, types))
    }
}

/// Whether a guard rules out that there's a function at the path in a value, or anywhere in what's
/// there: a value with one can have the declared types, but not the narrowed ones, which the guard
/// has shown that it has. All of them have been substituted.
pub fn rules_out_function(
    arena: &mut Arena<Type>,
    builtins: &BuiltinTypes,
    struct_checks: &mut StructChecks,
    declared: &[TypeId],
    narrowed: &[TypeId],
    &FunctionPosition {
        path,
        is_anywhere,
        structs,
    }: &FunctionPosition<'_>,
) -> bool {
    for &(depth, semantic) in structs {
        let [declared, narrowed] =
            [declared, narrowed].map(|types| types_at_path(arena, types, &path[..depth]));

        if struct_checks.can_be(arena, builtins, semantic, declared)
            && !struct_checks.can_be(arena, builtins, semantic, narrowed)
        {
            return true;
        }
    }

    // A field that has a function although its type says that it doesn't, which a cast that isn't
    // checked allows, isn't ruled out because the same part of another struct can be one
    let mut types: FxHashSet<TypeId> = declared.iter().copied().collect();

    for depth in 0..=path.len() {
        for &(_, semantic) in structs.iter().filter(|&&(at, _)| at == depth) {
            let kept = only_struct(arena, &types, semantic);

            if !kept.is_empty() {
                types = kept;
            }
        }

        if let Some(&step) = path.get(depth) {
            types = part_types(arena, types, step);
        }
    }

    let declared: Vec<TypeId> = types.into_iter().collect();
    let narrowed = types_at_path(arena, narrowed, path);
    let is_opaque = can_be_opaque(arena, builtins, &declared, is_anywhere);

    (is_opaque || can_be_function(arena, &declared, is_anywhere))
        && !can_be_function(arena, &narrowed, is_anywhere)
        && !can_be_opaque(arena, builtins, &narrowed, is_anywhere)
        // What's only known to be a pair can still be a function, which is built as one
        && !(is_opaque
            && has_leaf_in(arena, &narrowed, is_anywhere, |ty| matches!(ty, Type::Pair(_))))
}

/// The types that are the struct with the semantic type.
fn only_struct(
    arena: &Arena<Type>,
    types: &FxHashSet<TypeId>,
    semantic: TypeId,
) -> FxHashSet<TypeId> {
    let mut structs = FxHashSet::default();

    for &ty in types {
        for_each_leaf(arena, ty, Walk::ToStructs, |id, ty| {
            if matches!(ty, Type::Struct(ty) if ty.semantic == semantic) {
                structs.insert(id);
            }
        });
    }

    structs
}

/// Whether a value with the semantic type of a struct can have any of the types.
fn can_be(
    arena: &mut Arena<Type>,
    builtins: &BuiltinTypes,
    semantic: TypeId,
    types: &[TypeId],
) -> bool {
    if !only_struct(arena, &types.iter().copied().collect(), semantic).is_empty() {
        return true;
    }

    let union = union_of_parts(arena, types.to_vec());
    !matches!(
        check(arena, builtins, semantic, union),
        Ok(Check::Impossible)
    )
}

/// Whether a value that can have any of the types can be a function, or have one anywhere in it,
/// other than where the type doesn't say what the value is.
fn can_be_function(arena: &Arena<Type>, types: &[TypeId], is_anywhere: bool) -> bool {
    has_leaf_in(arena, types, is_anywhere, |ty| {
        matches!(ty, Type::Function(_) | Type::Unresolved)
    })
}

/// Whether a value that can have any of the types can be any value, or have a part that can be. The
/// types have been substituted.
pub fn can_be_opaque(
    arena: &mut Arena<Type>,
    builtins: &BuiltinTypes,
    types: &[TypeId],
    is_anywhere: bool,
) -> bool {
    if allows_any_value(arena, builtins, &types.iter().copied().collect()) {
        return true;
    }

    if !is_anywhere {
        return false;
    }

    let mut unions = Vec::new();

    types.iter().any(|&ty| {
        walk_parts(arena, ty, |id, ty| {
            if matches!(ty, Type::Union(_)) {
                unions.push(id);
            }

            is_opaque_leaf(ty)
        })
    }) || unions
        .into_iter()
        .any(|union| allows_any_value(arena, builtins, &FxHashSet::from_iter([union])))
}

fn has_leaf_in(
    arena: &Arena<Type>,
    types: &[TypeId],
    is_anywhere: bool,
    is_leaf: impl Fn(&Type) -> bool,
) -> bool {
    types.iter().any(|&ty| {
        if is_anywhere {
            walk_parts(arena, ty, |_, ty| is_leaf(ty))
        } else {
            has_leaf(arena, ty, &is_leaf)
        }
    })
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

/// Whether the check looks at something in what's at the path in a value of the type that the type
/// doesn't say anything about, since it's `Any` or a generic there, so it can be a function.
/// Checking a part that's known to be a function is an error instead (see
/// [`crate::CheckError::FunctionType`]). If the type, which has been substituted, isn't known,
/// that's anything it looks at.
pub fn checks_opaque_value(
    arena: &mut Arena<Type>,
    builtins: &BuiltinTypes,
    id: Option<TypeId>,
    path: &[PathStep],
    check: &Check,
) -> bool {
    let mut types = id.map(|id| FxHashSet::from_iter([id]));
    let mut checks = FxHashSet::from_iter([check]);

    for &step in path {
        types = types
            .filter(|types| !is_opaque(arena, builtins, types))
            .map(|types| follow(types, step, |types, step| parts(arena, types, step)));
        checks = follow(checks, step, |checks, step| {
            checks
                .iter()
                .flat_map(|check| parts_of_check(check, step))
                .collect()
        });
    }

    checks.into_iter().any(|check| match &types {
        Some(types) => checks_opaque_part(arena, builtins, types, check),
        None => checks_anything(check),
    })
}

/// What the check does with a part of a value that's a pair.
fn parts_of_check(check: &Check, step: TypePath) -> Vec<&Check> {
    match check {
        Check::And(checks) | Check::Or(checks) => checks
            .iter()
            .flat_map(|check| parts_of_check(check, step))
            .collect(),
        Check::Pair(first, rest) => vec![match step {
            TypePath::First => first,
            TypePath::Rest => rest,
        }],
        Check::None
        | Check::Impossible
        | Check::IsAtom { .. }
        | Check::IsPair { .. }
        | Check::Atom(_) => Vec::new(),
    }
}

/// Whether the check looks at the value at all.
fn checks_anything(check: &Check) -> bool {
    match check {
        Check::None | Check::Impossible => false,
        Check::And(checks) | Check::Or(checks) => checks.iter().any(checks_anything),
        Check::IsAtom { .. } | Check::IsPair { .. } | Check::Atom(_) | Check::Pair(..) => true,
    }
}

/// Like [`checks_opaque_value`], for a part that can have any of the types. They're kept in a set,
/// since a type that's recursive in several ways leads back to the same types at each level of the
/// check, and going through each of them separately would double the work at each level.
fn checks_opaque_part(
    arena: &mut Arena<Type>,
    builtins: &BuiltinTypes,
    types: &FxHashSet<TypeId>,
    check: &Check,
) -> bool {
    match check {
        Check::None | Check::Impossible => false,
        Check::And(checks) | Check::Or(checks) => checks
            .iter()
            .any(|check| checks_opaque_part(arena, builtins, types, check)),
        Check::IsAtom { .. } | Check::IsPair { .. } | Check::Atom(_) => {
            is_opaque(arena, builtins, types)
        }
        Check::Pair(first, rest) => {
            is_opaque(arena, builtins, types)
                || [(TypePath::First, first), (TypePath::Rest, rest)]
                    .into_iter()
                    .any(|(step, check)| {
                        let types = parts(arena, types, step);
                        checks_opaque_part(arena, builtins, &types, check)
                    })
        }
    }
}

fn is_opaque(arena: &mut Arena<Type>, builtins: &BuiltinTypes, types: &FxHashSet<TypeId>) -> bool {
    has_any_leaf(arena, types, |ty| matches!(ty, Type::Unresolved))
        || allows_any_value(arena, builtins, types)
}

#[cfg(test)]
mod tests {
    use crate::{AtomSemantic, count_steps, test_types::Db};

    use super::*;

    const FIRST: PathStep = PathStep::Part(TypePath::First);
    const REST: PathStep = PathStep::Part(TypePath::Rest);
    const RESTS: PathStep = PathStep::Rests;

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
            assert!(
                !may_contain_function(&mut db.arena, &db.builtins, ty),
                "{}",
                db.name(ty)
            );
        }

        for ty in [function, generic, any, functions, with_functions] {
            assert!(
                may_contain_function(&mut db.arena, &db.builtins, ty),
                "{}",
                db.name(ty)
            );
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
                checks_opaque_value(&mut db.arena, &db.builtins, Some(ty), &[], check),
                expected,
                "{} {check:?}",
                db.name(ty)
            );
        }
    }

    #[test]
    fn only_checks_of_what_is_at_the_path_matter() {
        let mut db = Db::new();
        let int = db.builtins.int;
        let any = db.alloc(Type::Any);
        let pair = db.pair(int, any);

        let is_atom = Check::IsAtom {
            can_be_truthy: true,
        };
        let first = Check::Pair(Box::new(is_atom.clone()), Box::new(Check::None));
        let rest = Check::Pair(Box::new(Check::None), Box::new(is_atom.clone()));
        let both = Check::And(vec![first.clone(), rest.clone()]);

        for (ty, step, check, expected) in [
            (Some(pair), REST, &rest, true),
            (Some(pair), REST, &both, true),
            (Some(pair), REST, &first, false),
            (Some(pair), REST, &is_atom, false),
            (Some(pair), FIRST, &first, false),
            (Some(any), FIRST, &first, true),
            (Some(any), FIRST, &rest, false),
            (None, FIRST, &both, true),
            (None, FIRST, &rest, false),
        ] {
            assert_eq!(
                checks_opaque_value(&mut db.arena, &db.builtins, ty, &[step], check),
                expected,
                "{ty:?} {step:?} {check:?}"
            );
        }

        // What's in the rest can be anything, unlike the first
        for (path, expected) in [
            (&[][..], true),
            (&[FIRST], false),
            (&[REST], true),
            (&[REST, FIRST], true),
        ] {
            assert_eq!(
                contains_opaque_value(&mut db.arena, &db.builtins, pair, path, &|_, _| false),
                expected,
                "{path:?}"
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

        assert!(checks_opaque_value(
            &mut db.arena,
            &db.builtins,
            Some(opaque),
            &[],
            &nested(3)
        ));

        let mut steps = |levels| {
            let check = nested(levels);
            let (is_opaque, steps) = count_steps(|| {
                checks_opaque_value(&mut db.arena, &db.builtins, Some(known), &[], &check)
            });
            assert!(!is_opaque);
            steps
        };

        // The number of ways to get to each level doesn't matter
        let (few, many) = (steps(8), steps(16));
        assert!(many < few * 3, "took {few} steps, then {many}");
    }

    fn contains_opaque(db: &mut Db, id: TypeId) -> bool {
        let id = substitute(&mut db.arena, id);
        contains_opaque_value(&mut db.arena, &db.builtins, id, &[], &|_, _| false)
    }

    fn is_function_at_path(db: &mut Db, id: TypeId, path: &[PathStep]) -> bool {
        let id = substitute(&mut db.arena, id);
        is_function_at(&mut db.arena, &db.builtins, id, path, &|_, _| false)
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
        let mut path = vec![REST; 32];
        assert!(!is_function_at_path(&mut db, items, &path));
        path.push(FIRST);
        assert!(is_function_at_path(&mut db, items, &path));

        let pair = db.pair(function, any);
        assert!(is_function_at_path(&mut db, pair, &[FIRST]));
        assert!(!is_function_at_path(&mut db, pair, &[REST]));
        assert!(!is_function_at_path(&mut db, any, &[]));
        let either = db.union(&[function, pair]);
        assert!(!is_function_at_path(&mut db, either, &[REST]));

        // A type that also allows any value doesn't say what's done with a function
        let generic = db.generic("T");
        let int_pair = db.pair(function, int);
        let any_pair = db.pair(any, nil);
        for (types, path) in [
            ([function, any], &[][..]),
            ([function, generic], &[]),
            ([int_pair, any_pair], &[FIRST]),
            ([int_pair, any], &[FIRST]),
        ] {
            let ty = db.union(&types);
            assert!(!is_function_at_path(&mut db, ty, path), "{}", db.name(ty));
        }
        let or_int = db.union(&[function, int]);
        assert!(is_function_at_path(&mut db, or_int, &[]));

        // It isn't known what a type that's already been reported would have said
        let unresolved = db.builtins.unresolved;
        assert!(is_function_at_path(&mut db, unresolved, &[]));
        assert!(is_function_at_path(&mut db, unresolved, &[REST]));
        assert!(!contains_opaque(&mut db, unresolved));
        assert!(contains_opaque(&mut db, pair));
        assert!(!contains_opaque(&mut db, items));
    }

    #[test]
    fn functions_are_found_in_any_item_of_a_list() {
        let mut db = Db::new();
        let (int, nil) = (db.builtins.int, db.builtins.nil);
        let any = db.alloc(Type::Any);
        let function = db.function(&[int], int);

        // type Jobs = ((fn(Int) -> Int, Any), Jobs) | nil;
        let job = db.pair(function, any);
        let jobs = db.list(job);
        let one = db.pair(any, nil);
        let two = db.pair(function, one);

        for (ty, path, expected) in [
            (jobs, &[RESTS, FIRST, FIRST][..], true),
            (jobs, &[RESTS, FIRST, REST], false),
            (jobs, &[REST, RESTS, FIRST, FIRST], true),
            (jobs, &[RESTS, FIRST], false),
            // It could be the item that the type doesn't say anything about
            (two, &[FIRST], true),
            (two, &[RESTS, FIRST], false),
        ] {
            assert_eq!(is_function_at_path(&mut db, ty, path), expected, "{path:?}");
        }

        // The check only looks at the second part of the second item
        let is_atom = Check::IsAtom {
            can_be_truthy: true,
        };
        let second = |check| Check::Pair(Box::new(Check::None), Box::new(check));
        let first = |check| Check::Pair(Box::new(check), Box::new(Check::None));
        let check = second(first(second(is_atom)));

        for (path, expected) in [
            (&[RESTS, FIRST, REST][..], true),
            (&[RESTS, FIRST, FIRST], false),
            (&[REST, FIRST, REST], true),
            (&[FIRST, REST], false),
        ] {
            assert_eq!(
                checks_opaque_value(&mut db.arena, &db.builtins, None, path, &check),
                expected,
                "{path:?}"
            );
        }
    }

    #[test]
    fn type_that_spells_out_every_value_is_opaque() {
        let mut db = Db::new();
        let (int, bytes, bytes32, nil) = (
            db.builtins.int,
            db.builtins.bytes,
            db.builtins.bytes32,
            db.builtins.nil,
        );
        let function = db.function(&[int], int);

        // type Tree = atom | (Tree, Tree);
        let tree_of = |db: &mut Db, atoms: &[TypeId]| {
            let tree = db.declare_alias("Tree", &[]);
            let pair = db.pair(tree, tree);
            let inner = db.union(&[atoms, &[pair]].concat());
            db.define(tree, inner);
            tree
        };

        for (atoms, expected) in [
            (vec![bytes], true),
            (vec![int], true),
            (vec![function, bytes], true),
            (vec![nil], false),
            (vec![bytes32], false),
            (vec![function], false),
        ] {
            let tree = tree_of(&mut db, &atoms);
            let union = db.union(&[function, tree]);
            let pair = db.pair(union, int);

            for (ty, path) in [(union, &[][..]), (pair, &[FIRST]), (union, &[FIRST])] {
                // Only the first two always have a function there
                if path.is_empty() || ty == pair || atoms.contains(&function) {
                    let name = db.name(ty);
                    assert_eq!(is_function_at_path(&mut db, ty, path), !expected, "{name}");
                }

                let name = db.name(ty);
                assert_eq!(contains_opaque(&mut db, ty), expected, "{name}");
            }
        }
    }

    #[test]
    fn guards_rule_out_functions() {
        let mut db = Db::new();
        let (int, bytes) = (db.builtins.int, db.builtins.bytes);
        let any = db.alloc(Type::Any);
        let tree = db.builtins.recursive_any;
        let trees = db.builtins.recursive_any_pair;
        let function = db.function(&[int], int);
        let call = db.pair(int, function);
        let numbers = db.pair(int, int);
        let any_pair = db.pair(int, any);
        let rest = &[REST][..];

        for (declared, narrowed, path, is_anywhere, expected) in [
            // The guard leaves a type without the part that the function is in, or another one
            (vec![call, int], int, rest, false, true),
            (vec![call, int], int, &[], true, true),
            (vec![call, numbers], numbers, rest, false, true),
            (vec![call, int], call, rest, false, false),
            // The type already said that it wasn't a function, so a cast that isn't checked did
            (vec![numbers, int], int, &[], false, false),
            (vec![numbers, bytes], numbers, rest, false, false),
            // Something that can be any value is a pair if it's a function
            (vec![any], bytes, &[], false, true),
            (vec![any], trees, &[], false, false),
            (vec![any], trees, rest, false, false),
            (vec![any], trees, &[], true, false),
            (vec![any], numbers, rest, false, true),
            (vec![any_pair, bytes], any_pair, rest, false, false),
            // It doesn't matter whether it's `Any` or a type that spells out every value
            (vec![tree], bytes, &[], false, true),
            (vec![tree], trees, &[], true, false),
            (vec![tree, function], tree, &[], false, false),
        ] {
            assert_eq!(
                rules_out_function(
                    &mut db.arena,
                    &db.builtins,
                    &mut StructChecks::default(),
                    &declared,
                    &[narrowed],
                    &FunctionPosition {
                        path,
                        is_anywhere,
                        structs: &[],
                    }
                ),
                expected,
                "{} {path:?} {is_anywhere}",
                db.name(narrowed)
            );
        }

        // A struct that can't be the other one isn't there once the value is known to be the other,
        // even if both of them have a function there
        let [one, two] = [1, 2].map(|kind| {
            let kind = db.literal(AtomSemantic::Int, &[kind]);
            let fields = db.pair(kind, function);
            db.strukt("S", fields)
        });
        for (narrowed, expected) in [(one, false), (two, true)] {
            assert_eq!(
                rules_out_function(
                    &mut db.arena,
                    &db.builtins,
                    &mut StructChecks::default(),
                    &[one, two],
                    &[narrowed],
                    &FunctionPosition {
                        path: rest,
                        is_anywhere: false,
                        structs: &[(0, one)],
                    }
                ),
                expected
            );
        }
    }

    #[test]
    fn other_variants_are_left_out() {
        let mut db = Db::new();
        let int = db.builtins.int;
        let any = db.alloc(Type::Any);
        let function = db.function(&[int], int);
        let (with_function, with_any) = (db.pair(int, function), db.pair(int, any));
        let call = db.strukt("Call", with_function);
        let hash = db.strukt("Hash", with_any);
        let either = db.union(&[call, hash]);
        let pair = db.pair(either, int);

        let semantic = |db: &Db, id: TypeId| match &db.arena[id] {
            Type::Struct(ty) => ty.semantic,
            _ => unreachable!(),
        };
        let (call, hash) = (semantic(&db, call), semantic(&db, hash));

        let mut is_function = |ty, path: &[PathStep], at, other| {
            is_function_at(&mut db.arena, &db.builtins, ty, path, &|depth, variant| {
                depth == at && variant == other
            })
        };

        assert!(is_function(either, &[REST], 0, hash));
        assert!(!is_function(either, &[REST], 0, call));
        assert!(!is_function(either, &[REST], 1, hash));
        assert!(is_function(pair, &[FIRST, REST], 1, hash));
        assert!(!is_function(pair, &[FIRST, REST], 0, hash));
    }
}
