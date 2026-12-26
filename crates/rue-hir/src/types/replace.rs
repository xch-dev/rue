use std::collections::HashMap;

use rue_types::{Alias, BuiltinTypes, Pair, Type, TypeId};

use crate::{Database, Narrowing, TypePath};

/// Narrows the type at the given path within `from`, given what's known about the value at that
/// path. The type at the path becomes the intersection of its current type and the one it's known to
/// be, so that narrowing which has already been applied isn't lost.
///
/// A member of a union that can't have such a value at the path is left out, which narrows the other
/// parts of the value too. If none of them can, they're all kept, so that the other parts still have
/// a type in code that's never reached.
///
/// A type that's reached more than once by the same steps, such as in a union that repeats a type
/// at each level, is only narrowed once. Otherwise the work, and the result, would double at each
/// level of the path.
pub fn replace_type(
    db: &mut Database,
    builtins: &BuiltinTypes,
    from: TypeId,
    to: &Narrowing,
    path: &[TypePath],
) -> TypeId {
    // A guard on the whole value has no other parts to narrow
    if path.is_empty() {
        return rue_types::intersect(db.types_mut(), builtins, from, to.ty);
    }

    replace_type_impl(db, builtins, &mut HashMap::new(), from, to, path).ty
}

#[derive(Debug, Clone, Copy)]
struct Replaced {
    ty: TypeId,
    part: Part,
}

/// What's left of the type at the path. For a union, it's the last of these that a member has.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Part {
    /// There's an atom on the way there, which is left as it is.
    Missing,
    /// It can't have a value, so neither can the type that it's a part of.
    Impossible,
    /// It can have a value.
    Possible,
}

/// The narrowed types, keyed by the type and how much of the path was left when it was reached.
type ReplaceMemo = HashMap<(TypeId, usize), Replaced>;

fn replace_type_impl(
    db: &mut Database,
    builtins: &BuiltinTypes,
    memo: &mut ReplaceMemo,
    from: TypeId,
    to: &Narrowing,
    path: &[TypePath],
) -> Replaced {
    let key = (from, path.len());

    if let Some(&result) = memo.get(&key) {
        return result;
    }

    // Aliases and unions are walked through without consuming the path, so this goes as deep as
    // a chain of them
    let result = rue_types::grow_stack(|| replace_type_inner(db, builtins, memo, from, to, path));

    memo.insert(key, result);
    result
}

fn replace_type_inner(
    db: &mut Database,
    builtins: &BuiltinTypes,
    memo: &mut ReplaceMemo,
    from: TypeId,
    to: &Narrowing,
    path: &[TypePath],
) -> Replaced {
    let Some(next) = path.first().copied() else {
        let ty = rue_types::intersect(db.types_mut(), builtins, from, to.ty);

        let mut impossible = rue_types::is_uninhabited(db.types_mut(), ty);

        // This starts from the type before the intersection, which is only what it's intersected
        // with if that's a type parameter
        let mut left = from;

        for &not in &to.not {
            if impossible {
                break;
            }
            left = rue_types::subtract(db.types_mut(), builtins, left, not);
            impossible = rue_types::is_uninhabited(db.types_mut(), left);
        }

        let part = if impossible {
            Part::Impossible
        } else {
            Part::Possible
        };

        return Replaced { ty, part };
    };

    let (ty, part) = match db.ty(from).clone() {
        Type::Unresolved | Type::Generic(_) | Type::Function(_) | Type::Any => {
            (from, Part::Possible)
        }
        Type::Atom(_) => (from, Part::Missing),
        Type::Never => (from, Part::Impossible),
        Type::Ref(id) => return replace_type_impl(db, builtins, memo, id, to, path),
        // The instantiated type is narrowed, rather than the generic definition
        Type::Apply(_) => {
            let from = rue_types::substitute(db.types_mut(), from);
            return replace_type_impl(db, builtins, memo, from, to, path);
        }
        Type::Alias(alias) => {
            let inner = replace_type_impl(db, builtins, memo, alias.inner, to, path);
            let ty = Type::Alias(Alias {
                inner: inner.ty,
                ..alias
            });
            (db.alloc_type(ty), inner.part)
        }
        Type::Struct(ty) => {
            let inner = replace_type_impl(db, builtins, memo, ty.inner, to, path);
            let ty = ty.narrow(db.types_mut(), builtins, inner.ty);
            (db.alloc_type(Type::Struct(ty)), inner.part)
        }
        Type::Union(ty) => {
            let variants: Vec<_> = ty
                .types
                .into_iter()
                .map(|variant| replace_type_impl(db, builtins, memo, variant, to, path))
                .collect();

            let part = variants
                .iter()
                .map(|variant| variant.part)
                .max()
                .unwrap_or(Part::Missing);

            let types = variants
                .iter()
                .filter(|variant| variant.part == part || variant.part == Part::Missing)
                .map(|variant| variant.ty)
                .collect();

            (rue_types::union_of_parts(db.types_mut(), types), part)
        }
        Type::Pair(pair) => match next {
            TypePath::First => {
                let first = replace_type_impl(db, builtins, memo, pair.first, to, &path[1..]);
                let ty = Type::Pair(Pair::new(first.ty, pair.rest));
                (db.alloc_type(ty), first.part)
            }
            TypePath::Rest => {
                let rest = replace_type_impl(db, builtins, memo, pair.rest, to, &path[1..]);
                let ty = Type::Pair(Pair::new(pair.first, rest.ty));
                (db.alloc_type(ty), rest.part)
            }
        },
    };

    Replaced { ty, part }
}

#[cfg(test)]
mod tests {
    use std::collections::HashMap;

    use indexmap::IndexSet;
    use rue_types::{
        Alias, Apply, BuiltinTypes, FunctionType, Generic, Pair, Struct, Type, TypeId, Union,
    };

    use super::*;

    struct Ctx {
        db: Database,
        builtins: BuiltinTypes,
    }

    impl Ctx {
        fn new() -> Self {
            let mut db = Database::new();
            let builtins = BuiltinTypes::new(db.types_mut());
            Self { db, builtins }
        }

        fn pair(&mut self, first: TypeId, rest: TypeId) -> TypeId {
            self.db.alloc_type(Type::Pair(Pair::new(first, rest)))
        }

        fn union(&mut self, types: Vec<TypeId>) -> TypeId {
            self.db.alloc_type(Type::Union(Union::new(types)))
        }

        fn replace(&mut self, from: TypeId, to: TypeId, path: &[TypePath]) -> TypeId {
            replace_type(
                &mut self.db,
                &self.builtins,
                from,
                &Narrowing::new(to),
                path,
            )
        }

        fn name(&mut self, ty: TypeId) -> String {
            rue_types::stringify(self.db.types_mut(), ty)
        }
    }

    #[test]
    fn test_replace_root() {
        let mut ctx = Ctx::new();
        let b = ctx.builtins;

        // The root is narrowed to the intersection of the current type and the replacement
        let pair = ctx.pair(b.int, b.int);
        let from = ctx.union(vec![b.bytes32, b.nil, pair]);
        let ty = ctx.replace(from, b.atom, &[]);
        assert_eq!(ctx.name(ty), "Bytes32 | nil");

        let ty = ctx.replace(from, b.bytes32, &[]);
        assert_eq!(ctx.name(ty), "Bytes32");

        // If the current type is permissive, the replacement is used as is
        let ty = ctx.replace(b.permissive_any, b.int, &[]);
        assert_eq!(ctx.name(ty), "Int");
    }

    #[test]
    fn test_replace_pair() {
        let mut ctx = Ctx::new();
        let b = ctx.builtins;

        let first = ctx.union(vec![b.bytes32, b.nil]);
        let rest = ctx.union(vec![b.int, b.nil]);
        let from = ctx.pair(first, rest);

        let ty = ctx.replace(from, b.bytes32, &[TypePath::First]);
        assert_eq!(ctx.name(ty), "(Bytes32, Int | nil)");

        let ty = ctx.replace(from, b.nil, &[TypePath::Rest]);
        assert_eq!(ctx.name(ty), "(Bytes32 | nil, nil)");
    }

    #[test]
    fn test_replace_nested_pair() {
        let mut ctx = Ctx::new();
        let b = ctx.builtins;

        let inner_first = ctx.union(vec![b.bytes32, b.nil]);
        let inner = ctx.pair(inner_first, b.int);
        let from = ctx.pair(b.int, inner);

        let ty = ctx.replace(from, b.nil, &[TypePath::Rest, TypePath::First]);
        assert_eq!(ctx.name(ty), "(Int, (nil, Int))");
    }

    #[test]
    fn test_replace_union() {
        let mut ctx = Ctx::new();
        let b = ctx.builtins;

        // Every pair variant is narrowed, and atom variants are left alone
        let first = ctx.union(vec![b.bytes32, b.nil]);
        let pair_a = ctx.pair(first, b.int);
        let pair_b = ctx.pair(first, b.nil);
        let from = ctx.union(vec![pair_a, pair_b, b.nil]);

        let ty = ctx.replace(from, b.bytes32, &[TypePath::First]);
        assert_eq!(ctx.name(ty), "(Bytes32, Int) | (Bytes32, nil) | nil");
    }

    #[test]
    fn test_replace_impossible_members() {
        let mut ctx = Ctx::new();
        let b = ctx.builtins;

        // Only one of the pairs can have a pair in its first part, so the rest is narrowed too
        let any_pair = ctx.pair(b.permissive_any, b.permissive_any);
        let ints = ctx.pair(b.int, b.int);
        let atom = ctx.pair(b.bytes32, b.int);
        let pair = ctx.pair(ints, b.nil);
        let from = ctx.union(vec![atom, pair]);
        let ty = ctx.replace(from, any_pair, &[TypePath::First]);
        assert_eq!(ctx.name(ty), "((Int, Int), nil)");

        // It doesn't matter how deep the part or the union is
        let outer = ctx.pair(from, b.bytes32);
        let other = ctx.pair(atom, b.public_key);
        let nested = ctx.union(vec![outer, other]);
        let path = [TypePath::First, TypePath::First];
        let ty = ctx.replace(nested, any_pair, &path);
        assert_eq!(ctx.name(ty), "(((Int, Int), nil), Bytes32)");

        // If none of them can, the code is never reached, and the other parts keep their types
        let ty = ctx.replace(from, b.public_key, &[TypePath::First]);
        assert_eq!(ctx.name(ty), "(Never, Int) | (Never, nil)");

        // Even if there's an atom, which doesn't have the part
        let optional = ctx.union(vec![from, b.nil, b.never]);
        let ty = ctx.replace(optional, b.public_key, &[TypePath::First]);
        assert_eq!(ctx.name(ty), "(Never, Int) | (Never, nil) | nil | Never");

        let ty = ctx.replace(optional, any_pair, &[TypePath::First]);
        assert_eq!(ctx.name(ty), "((Int, Int), nil) | nil");

        // Nothing is known about the parts of these, so they're never ruled out
        let generic = ctx.db.alloc_type(Type::Generic(Generic { name: None }));
        let function = ctx.db.alloc_type(Type::Function(FunctionType {
            generics: Vec::new(),
            params: Vec::new(),
            nil_terminated: true,
            ret: b.int,
        }));
        for unknown in [generic, function, b.permissive_any] {
            let from = ctx.union(vec![atom, pair, unknown]);
            let ty = ctx.replace(from, any_pair, &[TypePath::First]);
            let expected = ctx.union(vec![pair, unknown]);
            assert_eq!(ctx.name(ty), ctx.name(expected));
        }
    }

    #[test]
    fn test_replace_after_failed_guards() {
        let mut ctx = Ctx::new();
        let b = ctx.builtins;

        // What's left of the first part is an `Int`, which `nil` and `Bytes32` are too, but they
        // aren't what's left of it in the other pairs
        let int = ctx.pair(b.int, b.int);
        let nil = ctx.pair(b.nil, b.public_key);
        let hash = ctx.pair(b.bytes32, b.nil);
        let from = ctx.union(vec![int, nil, hash]);

        let mut replace = |ty, not: &[TypeId]| {
            let not = not.to_vec();
            let path = [TypePath::First];
            let narrowing = Narrowing { ty, not };
            let ty = replace_type(&mut ctx.db, &ctx.builtins, from, &narrowing, &path);
            ctx.name(ty)
        };

        assert_eq!(replace(b.int, &[b.nil]), "(Int, Int) | (Bytes32, nil)");
        assert_eq!(replace(b.int, &[b.nil, b.bytes32]), "(Int, Int)");

        // None of them are left, so they're all kept
        assert_eq!(
            replace(b.int, &[b.int]),
            "(Int, Int) | (nil, PublicKey) | (Bytes32, nil)"
        );
    }

    #[test]
    fn test_replace_alias() {
        let mut ctx = Ctx::new();
        let b = ctx.builtins;

        let first = ctx.union(vec![b.bytes32, b.nil]);
        let inner = ctx.pair(first, b.int);
        let from = ctx.db.alloc_type(Type::Alias(Alias {
            name: None,
            inner,
            generics: vec![],
        }));

        let ty = ctx.replace(from, b.nil, &[TypePath::First]);

        let Type::Alias(alias) = ctx.db.ty(ty).clone() else {
            panic!("expected alias");
        };

        assert_eq!(ctx.name(alias.inner), "(nil, Int)");
    }

    #[test]
    fn test_replace_struct() {
        let mut ctx = Ctx::new();
        let b = ctx.builtins;

        let first = ctx.union(vec![b.bytes32, b.nil]);
        let inner = ctx.pair(first, b.nil);
        let semantic = ctx.db.alloc_type(Type::Unresolved);
        *ctx.db.ty_mut(semantic) = Type::Struct(Struct {
            name: None,
            semantic,
            inner,
            generics: vec![],
            fields: IndexSet::from(["value".to_string()]),
            nil_terminated: true,
            layout: rue_types::StructLayout::List,
            narrowed: false,
        });

        let ty = ctx.replace(semantic, b.bytes32, &[TypePath::First]);

        let Type::Struct(ty) = ctx.db.ty(ty).clone() else {
            panic!("expected struct");
        };

        assert_eq!(ty.semantic, semantic);
        assert_eq!(ctx.name(ty.inner), "(Bytes32, nil)");
    }

    #[test]
    fn test_replace_generic() {
        let mut ctx = Ctx::new();
        let b = ctx.builtins;

        let generic = ctx.db.alloc_type(Type::Generic(Generic { name: None }));

        // There's no structure to narrow within a generic type
        let ty = ctx.replace(generic, b.int, &[TypePath::First]);
        assert_eq!(ty, generic);

        // But the generic type itself can be narrowed
        let ty = ctx.replace(generic, b.int, &[]);
        assert_eq!(ctx.name(ty), "Int");
    }

    #[test]
    fn test_replace_apply() {
        let mut ctx = Ctx::new();
        let b = ctx.builtins;

        let generic = ctx.db.alloc_type(Type::Generic(Generic { name: None }));
        let first = ctx.union(vec![b.bytes32, b.nil]);
        let inner = ctx.pair(first, generic);
        let from = ctx.db.alloc_type(Type::Apply(Apply::new(
            inner,
            HashMap::from([(generic, b.int)]),
        )));

        // The instantiated type is narrowed
        let ty = ctx.replace(from, b.bytes32, &[TypePath::First]);
        assert_eq!(ctx.name(ty), "(Bytes32, Int)");

        // The value at a generic position can be narrowed as well, keeping its semantic
        let ty = ctx.replace(from, b.nil, &[TypePath::Rest]);
        assert_eq!(ctx.name(ty), "(Bytes32 | nil, 0)");
    }

    #[test]
    fn test_replace_atom_path() {
        let mut ctx = Ctx::new();
        let b = ctx.builtins;

        // Atoms don't have a first or rest, so there's nothing to narrow
        let ty = ctx.replace(b.int, b.nil, &[TypePath::First]);
        assert_eq!(ty, b.int);
    }

    #[test]
    fn test_replace_type_at_two_depths() {
        let mut ctx = Ctx::new();
        let b = ctx.builtins;

        // The same pair is reached with different amounts of the path left, so a different part of
        // it is narrowed each time
        let value = ctx.union(vec![b.bytes32, b.nil]);
        let last = ctx.pair(value, b.nil);
        let shared = ctx.pair(value, last);
        let deeper = ctx.pair(b.int, shared);
        let from = ctx.union(vec![deeper, shared]);

        let ty = ctx.replace(from, b.bytes32, &[TypePath::Rest, TypePath::First]);
        assert_eq!(
            ctx.name(ty),
            "(Int, (Bytes32, (Bytes32 | nil, nil))) | (Bytes32 | nil, (Bytes32, nil))"
        );
    }

    #[test]
    fn test_replace_repeated_types() {
        let mut ctx = Ctx::new();
        let b = ctx.builtins;

        // Each level repeats the one below it, so there are 2^16 ways to reach the innermost pair
        let levels = 16;
        let first = ctx.union(vec![b.bytes32, b.nil]);
        let mut from = ctx.pair(first, b.nil);
        let mut path = vec![TypePath::First];

        for _ in 0..levels {
            let left = ctx.pair(b.int, from);
            let right = ctx.pair(b.nil, from);
            from = ctx.union(vec![left, right]);
            path.insert(0, TypePath::Rest);
        }

        let before = ctx.db.types().len();
        let mut ty = ctx.replace(from, b.bytes32, &path);
        let allocated = ctx.db.types().len() - before;

        // But each of the types is only narrowed once
        assert!(allocated < 100, "allocated {allocated} types");

        // Both members of each level are narrowed, down to the innermost pair
        for _ in 0..levels {
            let Type::Union(union) = ctx.db.ty(ty).clone() else {
                panic!("expected union");
            };

            let rests: Vec<_> = union
                .types
                .iter()
                .map(|&member| match ctx.db.ty(member) {
                    Type::Pair(pair) => pair.rest,
                    _ => panic!("expected pair"),
                })
                .collect();

            assert_eq!(rests, [rests[0]; 2]);
            ty = rests[0];
        }

        assert_eq!(ctx.name(ty), "(Bytes32, nil)");
    }
}
