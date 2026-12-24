//! The walk over the members of a union that several operations share, down through references,
//! aliases, nested unions and (unless they're wanted as they are) structs, to the types that
//! aren't any of those.

use std::{convert::Infallible, ops::ControlFlow};

use id_arena::Arena;

use crate::{FxHashSet, Type, TypeId, grow_stack, step};

/// What a walk over the leaves of a type goes through, and what it treats as the same leaf.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Walk {
    /// Goes through structs, and visits each type once.
    Leaves,
    /// Stops at structs, which are leaves, and visits each type once.
    ToStructs,
    /// Stops at aliases and structs, which are leaves, and visits each type once.
    ToNamed,
}

/// An empty union is visited as `Never`, which it's the same as, so that every walk treats the two
/// the same way.
const NEVER: &Type = &Type::Never;

/// Calls `visit` on each leaf of the type, in the order the members are written, A leaf
/// is never a reference, a union or an application, and is only a struct with [`Walk::ToStructs`] or
/// [`Walk::ToNamed`], and only an alias with [`Walk::ToNamed`].
///
/// A type that's reached again is skipped, along with everything under it, since it would only add
/// the same leaves again: a union that repeats a type at each level, such as `type U1 = U0 | U0`,
/// would otherwise double the work at each level (#472, #496). This also stops at a
/// non-contractive cycle, which doesn't add any leaves.
///
/// The walk stops as soon as `visit` breaks, and returns what it broke with.
pub(crate) fn walk_leaves<B>(
    arena: &Arena<Type>,
    id: TypeId,
    walk: Walk,
    visit: impl FnMut(TypeId, &Type) -> ControlFlow<B>,
) -> ControlFlow<B> {
    let mut walker = Walker {
        arena,
        walk,
        visit,
        seen: FxHashSet::default(),
    };

    walker.walk(id)
}

/// Like [`walk_leaves`], for a visit that never stops the walk.
pub(crate) fn for_each_leaf(
    arena: &Arena<Type>,
    id: TypeId,
    walk: Walk,
    mut visit: impl FnMut(TypeId, &Type),
) {
    let ControlFlow::Continue(()) = walk_leaves::<Infallible>(arena, id, walk, |id, ty| {
        visit(id, ty);
        ControlFlow::Continue(())
    });
}

struct Walker<'a, F> {
    arena: &'a Arena<Type>,
    walk: Walk,
    visit: F,
    /// The types that have been reached.
    seen: FxHashSet<TypeId>,
}

impl<B, F> Walker<'_, F>
where
    F: FnMut(TypeId, &Type) -> ControlFlow<B>,
{
    fn walk(&mut self, id: TypeId) -> ControlFlow<B> {
        step();

        if !self.seen.insert(id) {
            return ControlFlow::Continue(());
        }

        grow_stack(|| self.walk_inner(id))
    }

    fn walk_inner(&mut self, id: TypeId) -> ControlFlow<B> {
        let arena = self.arena;

        match &arena[id] {
            Type::Apply(_) => unreachable!(),
            &Type::Ref(inner) => self.walk(inner),
            Type::Alias(alias) if self.walk != Walk::ToNamed => self.walk(alias.inner),
            Type::Struct(ty) if self.walk == Walk::Leaves => self.walk(ty.inner),
            Type::Union(union) if union.types.is_empty() => (self.visit)(id, NEVER),
            Type::Union(union) => {
                for &member in &union.types {
                    self.walk(member)?;
                }

                ControlFlow::Continue(())
            }
            ty => (self.visit)(id, ty),
        }
    }
}

#[cfg(test)]
mod tests {
    use crate::{extract_atoms, test_types::Db};

    use super::*;

    /// The leaves of a type, in the order they're visited.
    fn leaves(db: &Db, id: TypeId, walk: Walk) -> Vec<TypeId> {
        let mut leaves = Vec::new();
        for_each_leaf(&db.arena, id, walk, |id, _| {
            leaves.push(id);
        });
        leaves
    }

    #[test]
    fn test_walk_leaves_modes() {
        let mut db = Db::new();
        let (int, nil) = (db.builtins.int, db.builtins.nil);
        let a = db.alias("A", &[], int);
        let b = db.alias("B", &[], int);
        let s = db.strukt("S", a);
        let union = db.union(&[s, a, b, a, nil, s]);

        // Each type is visited once, however many aliases and structs it's in
        assert_eq!(leaves(&db, union, Walk::Leaves), [int, nil]);

        // A struct is a leaf of its own if it's wanted as it is, and so is an alias
        assert_eq!(leaves(&db, union, Walk::ToStructs), [s, int, nil]);
        assert_eq!(leaves(&db, union, Walk::ToNamed), [s, a, b, nil]);
    }

    #[test]
    fn test_walk_leaves_stops() {
        let mut db = Db::new();
        let (int, nil, bytes) = (db.builtins.int, db.builtins.nil, db.builtins.bytes);
        let union = db.union(&[int, nil, bytes]);

        let mut visited = Vec::new();
        let result = walk_leaves(&db.arena, union, Walk::Leaves, |id, _| {
            visited.push(id);
            if id == nil {
                ControlFlow::Break(id)
            } else {
                ControlFlow::Continue(())
            }
        });

        assert_eq!(result, ControlFlow::Break(nil));
        assert_eq!(visited, [int, nil]);
    }

    #[test]
    fn test_walk_leaves_empty_union() {
        let mut db = Db::new();
        let int = db.builtins.int;
        let empty = db.union(&[]);
        let union = db.union(&[int, empty]);

        // An empty union is visited as `Never`, which contributes nothing, and so makes a strict
        // extraction empty
        assert!(matches!(
            extract_atoms(&mut db.arena, union, false),
            Some(crate::Atoms::Unrestricted)
        ));
        assert!(extract_atoms(&mut db.arena, union, true).is_none());
    }
}
