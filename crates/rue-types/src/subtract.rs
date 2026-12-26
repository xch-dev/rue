use id_arena::Arena;
use log::{Level, log_enabled, trace};

use crate::{
    Alias, BuiltinTypes, Comparison, ComparisonContext, FieldShape, FxHashMap, FxHashSet,
    IntersectContext, MAX_CHECK_DEPTH, OverlapMemo, Pair, Struct, Type, TypeId, Union, Walk,
    compare_impl, extract_pairs_substituted, for_each_leaf, grow_stack, intersect_substituted,
    reachable, reaches_cycle, reaches_non_contractive_cycle, step, stringify_substituted,
    substitute, types_may_overlap, union_of_parts,
};

pub fn subtract(
    arena: &mut Arena<Type>,
    builtins: &BuiltinTypes,
    lhs_id: TypeId,
    rhs_id: TypeId,
) -> TypeId {
    subtract_detailed(arena, builtins, lhs_id, rhs_id).type_id
}

/// The result of a subtraction, along with how precise it is.
#[derive(Debug, Clone)]
pub struct Subtracted {
    pub type_id: TypeId,
    /// The structs that would have been split into more than `MAX_STRUCT_COPIES` copies, so the
    /// pairs at each level of their fields were merged instead, which makes the result wider than
    /// it could be (see `merge_spine`).
    pub merged_structs: Vec<TypeId>,
}

/// Like `subtract`, but also says which structs were merged rather than split.
pub fn subtract_detailed(
    arena: &mut Arena<Type>,
    builtins: &BuiltinTypes,
    lhs_id: TypeId,
    rhs_id: TypeId,
) -> Subtracted {
    let lhs_id = substitute(arena, lhs_id);
    let rhs_id = substitute(arena, rhs_id);

    // These should be rejected before reaching this point, but they would recurse forever. Like
    // `intersect`, the intersections of the parts of pairs (see `split_pair`) rely on this
    if reaches_non_contractive_cycle(arena, lhs_id) || reaches_non_contractive_cycle(arena, rhs_id)
    {
        return Subtracted {
            type_id: lhs_id,
            merged_structs: Vec::new(),
        };
    }

    let names = log_enabled!(Level::Trace).then(|| {
        (
            stringify_substituted(arena, lhs_id),
            stringify_substituted(arena, rhs_id),
        )
    });

    if let Some((lhs_name, rhs_name)) = &names {
        trace!("Subtracting {lhs_name} from {rhs_name}");
    }

    let result = subtract_impl(arena, builtins, lhs_id, rhs_id);

    if let Some((lhs_name, rhs_name)) = &names {
        let new_name = stringify_substituted(arena, result.type_id);
        trace!("Subtraction from {lhs_name} to {rhs_name} yielded {new_name}");
    }

    result
}

fn subtract_impl(
    arena: &mut Arena<Type>,
    builtins: &BuiltinTypes,
    lhs_id: TypeId,
    rhs_id: TypeId,
) -> Subtracted {
    let first_new = arena.len();
    let mut cx = Subtraction {
        first_new,
        ..Subtraction::default()
    };
    let mut left = remaining(arena, builtins, &mut cx, lhs_id, rhs_id);

    // The pairs that were split before the limit would make the type much larger, but hardly any
    // narrower, so only the variants that are covered as a whole are removed
    if cx.gave_up {
        cx = Subtraction {
            first_new,
            gave_up: true,
            ..Subtraction::default()
        };
        left = remaining(arena, builtins, &mut cx, lhs_id, rhs_id);
    }

    let type_id = match left {
        Part::Unchanged => lhs_id,
        Part::Removed => arena.alloc(Type::Never),
        Part::Narrowed(type_id) => type_id,
    };

    Subtracted {
        type_id,
        merged_structs: merged_structs_in(arena, type_id, &cx.merged_structs),
    }
}

/// The structs that were merged in the result. A part of a pair can be merged and then thrown away,
/// such as when the other part is left as it was, so the pair is kept whole.
fn merged_structs_in(arena: &Arena<Type>, type_id: TypeId, merged: &[MergedStruct]) -> Vec<TypeId> {
    if merged.is_empty() {
        return Vec::new();
    }

    let reachable = reachable(arena, type_id);
    let mut structs = Vec::new();

    for merged in merged {
        if reachable.contains(&merged.merged) && !structs.contains(&merged.semantic) {
            structs.push(merged.semantic);
        }
    }

    structs
}

/// The state of one subtraction, which is shared by the subtractions of the parts of its pairs.
#[derive(Default)]
struct Subtraction {
    /// The subtractions in progress, to stop at a cycle through the parts of recursive types.
    stack: FxHashSet<(TypeId, TypeId)>,
    /// What's left of each variant once a target is subtracted from it. The same subtraction can be
    /// reached through either part of the pairs in a target, so this keeps nested splits from being
    /// exponential.
    variants: FxHashMap<(TypeId, TypeId), Outcome>,
    /// Shared by every comparison, since they all start from an empty stack. Otherwise each part
    /// of a nested split would compare the whole of the types it's given again.
    comparison: ComparisonContext<'static>,
    /// The structs whose pairs were merged rather than split (see `Subtracted::merged_structs`).
    merged_structs: Vec<MergedStruct>,
    /// Shared by every intersection, for the same reason.
    intersection: IntersectContext,
    /// Shared by every overlap check, for the same reason.
    overlap: OverlapMemo,
    /// The index of the first type that was made by this subtraction.
    first_new: usize,
    /// How many of the subtractions in progress are of each target, from a type that was made by
    /// this subtraction.
    targets: FxHashMap<TypeId, usize>,
    /// Whether a target was repeated more than `MAX_REPEATS` times, so pairs aren't split anymore.
    gave_up: bool,
}

/// Whether every value of `lhs_id` passes a check against `rhs_id`. The types have already been
/// substituted, so they can be compared directly.
fn covered(
    arena: &Arena<Type>,
    builtins: &BuiltinTypes,
    cx: &mut Subtraction,
    lhs_id: TypeId,
    rhs_id: TypeId,
) -> bool {
    compare_impl(
        arena,
        builtins,
        &mut cx.comparison,
        lhs_id,
        rhs_id,
        None,
        None,
    ) <= Comparison::Cast
}

/// A struct whose pairs were merged rather than split.
#[derive(Debug, Clone, Copy)]
struct MergedStruct {
    /// The struct that was merged.
    semantic: TypeId,
    /// The merged copy of it.
    merged: TypeId,
}

/// What's left of a variant once a target is subtracted from it.
#[derive(Debug, Clone)]
enum Outcome {
    Unchanged,
    Removed,
    /// The variant is replaced by these types, in each of the aliases and structs it's in.
    Narrowed(Vec<TypeId>),
}

/// What's left of a type once a target is subtracted from it.
#[derive(Debug, Clone, Copy)]
enum Part {
    Unchanged,
    Removed,
    Narrowed(TypeId),
}

/// The most pairs that a pair variant can be split into. Splitting by a target pair whose parts
/// both differ adds a pair, so a target with many such pairs would otherwise multiply the variants
/// of the type. Past this, the remaining pairs are kept whole, which is only wider than it could be.
pub(crate) const MAX_SPLIT_PAIRS: usize = 16;

/// How many of the subtractions in progress can be of the same target, from new types that are
/// recursive. The pairs that a pair is split into have new types as their parts, so for types that
/// are recursive through each other, a part can lead back to the same target with a new, larger
/// type each time, and never end. Past this, pairs are kept whole, which is only wider than it
/// could be.
///
/// Only a subtraction that never ends needs this. The targets are all parts of the original one, so
/// it comes back to one of them over and over, each time from another type. Those have to be new,
/// since there are only so many parts of the original type, and recursive, since each step into a
/// type that isn't gets closer to its end. Each step goes as deep into the type as a check does, so
/// this is how deep a check can go. The compiler only subtracts types that it can check, and
/// `split_pair` leaves out the parts that a check doesn't look at, so it's hardly ever reached.
const MAX_REPEATS: usize = MAX_CHECK_DEPTH;

/// Subtracts `rhs_id` from `lhs_id`, by removing or narrowing each of its variants, and rebuilding
/// the aliases, structs and unions they're in around what's left of them (see `Rebuild`).
///
/// A pair variant that isn't covered as a whole is split by the pairs in the target (see
/// `split_pair`).
fn remaining(
    arena: &mut Arena<Type>,
    builtins: &BuiltinTypes,
    cx: &mut Subtraction,
    lhs_id: TypeId,
    rhs_id: TypeId,
) -> Part {
    grow_stack(|| remaining_inner(arena, builtins, cx, lhs_id, rhs_id))
}

fn remaining_inner(
    arena: &mut Arena<Type>,
    builtins: &BuiltinTypes,
    cx: &mut Subtraction,
    lhs_id: TypeId,
    rhs_id: TypeId,
) -> Part {
    step();

    cx.stack.insert((lhs_id, rhs_id));

    let is_new = lhs_id.index() >= cx.first_new;

    if is_new {
        *cx.targets.entry(rhs_id).or_default() += 1;
    }

    let mut rhs_pairs = None;
    let mut changed = false;

    for variant in variants_of(arena, builtins, lhs_id) {
        let key = (variant, rhs_id);

        if let Some(outcome) = cx.variants.get(&key) {
            changed |= !matches!(outcome, Outcome::Unchanged);
            continue;
        }

        let outcome = if covered(arena, builtins, cx, variant, rhs_id) {
            Outcome::Removed
        } else if let Type::Pair(pair) = arena[variant]
            && !cx.gave_up
        {
            let rhs_pairs =
                rhs_pairs.get_or_insert_with(|| extract_pairs_substituted(arena, rhs_id));
            split_pair(arena, builtins, cx, pair, rhs_pairs)
        } else {
            Outcome::Unchanged
        };

        changed |= !matches!(outcome, Outcome::Unchanged);
        cx.variants.insert(key, outcome);
    }

    cx.stack.remove(&(lhs_id, rhs_id));

    if is_new {
        *cx.targets.entry(rhs_id).or_default() -= 1;
    }

    if !changed {
        return Part::Unchanged;
    }

    let mut rebuild = Rebuild {
        builtins,
        variants: &cx.variants,
        merged_structs: &mut cx.merged_structs,
        rhs_id,
        rebuilt: FxHashMap::default(),
    };

    match rebuild.rebuild(arena, lhs_id).type_id {
        Some(type_id) => Part::Narrowed(type_id),
        None => Part::Removed,
    }
}

/// Subtracts each of the pairs in the target from the pair, one at a time.
///
/// If one part of a target pair covers that part of the pair, only the other part is split:
/// `(X, Y) - (P, Y) = (X - P, Y)`, since the values that fail the check against `(P, Y)` are
/// exactly the ones whose first value isn't a `P`. If neither part is covered, the pair is split in
/// two: `(X, Y) - (P, Q) = (X - P, Y) | (X & P, Y - Q)`, where `X & P` is the intersection. A value
/// fails the check if its first value isn't a `P`, or if it is but its rest isn't a `Q`.
fn split_pair(
    arena: &mut Arena<Type>,
    builtins: &BuiltinTypes,
    cx: &mut Subtraction,
    pair: Pair,
    rhs_pairs: &[Pair],
) -> Outcome {
    let mut pairs = vec![(pair.first, pair.rest)];
    let mut changed = false;

    for rhs in rhs_pairs {
        let mut next = Vec::with_capacity(pairs.len());

        for (index, &(first, rest)) in pairs.iter().enumerate() {
            let first_covered = covered(arena, builtins, cx, first, rhs.first);
            let rest_covered = covered(arena, builtins, cx, rest, rhs.rest);

            match (first_covered, rest_covered) {
                (true, true) => changed = true,
                (false, true) | (true, false) => {
                    let narrowed = if rest_covered {
                        subtract_part(arena, builtins, cx, first, rhs.first)
                    } else if !types_may_overlap(arena, builtins, first, rhs.first, &mut cx.overlap)
                    {
                        // Every first value would be a `P` but none can be, so there aren't any, and
                        // the pair has no values either. A check doesn't look at the rest, so there
                        // may be no end to subtracting from it.
                        Part::Removed
                    } else {
                        subtract_part(arena, builtins, cx, rest, rhs.rest)
                    };

                    match narrowed {
                        Part::Unchanged => next.push((first, rest)),
                        Part::Removed => changed = true,
                        Part::Narrowed(part) => {
                            changed = true;
                            next.push(if rest_covered {
                                (part, rest)
                            } else {
                                (first, part)
                            });
                        }
                    }
                }
                (false, false) => {
                    // Each pair that's left to split may still be split in two
                    if next.len() + (pairs.len() - index) >= MAX_SPLIT_PAIRS {
                        next.push((first, rest));
                        continue;
                    }

                    // If either part is unchanged by its subtraction, the two pairs would cover
                    // the whole pair again
                    let first_left = subtract_part(arena, builtins, cx, first, rhs.first);

                    if matches!(first_left, Part::Unchanged) {
                        next.push((first, rest));
                        continue;
                    }

                    // If there's no `X & P`, there's only one pair left. It can still have changed, by
                    // losing variants that have no values. The rest isn't subtracted from here or if
                    // the first is unchanged, the same as a check doesn't look at it if the first
                    // can't match. For types that are recursive through each other, that's what makes
                    // a subtraction end if there's a check for it.
                    if !types_may_overlap(arena, builtins, first, rhs.first, &mut cx.overlap) {
                        changed = true;

                        if let Part::Narrowed(first_left) = first_left {
                            next.push((first_left, rest));
                        }

                        continue;
                    }

                    let rest_left = subtract_part(arena, builtins, cx, rest, rhs.rest);

                    if matches!(rest_left, Part::Unchanged) {
                        next.push((first, rest));
                        continue;
                    }

                    changed = true;

                    if let Part::Narrowed(first_left) = first_left {
                        next.push((first_left, rest));
                    }

                    if let Part::Narrowed(rest_left) = rest_left {
                        // If every first value is a `P`, the intersection is the first part itself
                        let both = if matches!(first_left, Part::Removed) {
                            first
                        } else {
                            intersect_substituted(
                                arena,
                                builtins,
                                &mut cx.intersection,
                                first,
                                rhs.first,
                            )
                        };

                        next.push((both, rest_left));
                    }
                }
            }
        }

        pairs = next;
    }

    if pairs.is_empty() {
        Outcome::Removed
    } else if changed {
        Outcome::Narrowed(
            pairs
                .into_iter()
                .map(|(first, rest)| arena.alloc(Type::Pair(Pair::new(first, rest))))
                .collect(),
        )
    } else {
        Outcome::Unchanged
    }
}

/// Subtracts a part of a target pair from a part of a pair.
///
/// The parts of a recursive type can lead back to a subtraction that's already in progress, such
/// as `L - R` with `type L = 2 | (1, L)` and `type R = 1 | (1, R)`. That part is kept whole, so the
/// result is only wider than it could be.
fn subtract_part(
    arena: &mut Arena<Type>,
    builtins: &BuiltinTypes,
    cx: &mut Subtraction,
    lhs_id: TypeId,
    rhs_id: TypeId,
) -> Part {
    cx.gave_up |= lhs_id.index() >= cx.first_new
        && cx
            .targets
            .get(&rhs_id)
            .is_some_and(|&count| count >= MAX_REPEATS)
        && reaches_cycle(arena, lhs_id);

    if cx.gave_up || cx.stack.contains(&(lhs_id, rhs_id)) {
        return Part::Unchanged;
    }

    remaining(arena, builtins, cx, lhs_id, rhs_id)
}

/// What a type becomes once its variants have been removed or narrowed.
#[derive(Debug, Clone, Copy)]
struct Rebuilt {
    /// `None` if none of its variants are left.
    type_id: Option<TypeId>,
    /// Whether any of its variants was removed or narrowed.
    narrowed: bool,
}

/// Rebuilds a type around what's left of its variants, which have all been worked out already.
///
/// A variant can be reached through many different paths of aliases and structs: a union that
/// repeats a type at each level, such as `type U1 = U0 | U0`, doubles them at each level (#496),
/// since every reference to an alias is substituted into a type of its own. Which aliases and
/// structs a variant is in matters, since that's how it's displayed and what it can be assigned to,
/// so none of the paths can be dropped. Instead, each type is rebuilt once and shared by everything
/// that refers to it, so the work and the result grow with the size of the type rather than with
/// the number of paths.
struct Rebuild<'a> {
    builtins: &'a BuiltinTypes,
    variants: &'a FxHashMap<(TypeId, TypeId), Outcome>,
    merged_structs: &'a mut Vec<MergedStruct>,
    rhs_id: TypeId,
    /// The types that have been rebuilt. This isn't kept for other subtractions of the same target,
    /// since what's left of a variant can be replaced once a subtraction that was in progress when
    /// it was first worked out is done (see `subtract_part`).
    rebuilt: FxHashMap<TypeId, Rebuilt>,
}

impl Rebuild<'_> {
    fn rebuild(&mut self, arena: &mut Arena<Type>, id: TypeId) -> Rebuilt {
        if let Some(&rebuilt) = self.rebuilt.get(&id) {
            return rebuilt;
        }

        step();

        let rebuilt = grow_stack(|| self.rebuild_members(arena, id));
        self.rebuilt.insert(id, rebuilt);
        rebuilt
    }

    /// Rebuilds each of the members of a union, or the type itself if it isn't one. The aliases and
    /// structs come first, followed by the variants that aren't in one.
    fn rebuild_members(&mut self, arena: &mut Arena<Type>, id: TypeId) -> Rebuilt {
        let mut named = Vec::new();
        let mut variants = Vec::new();

        for_each_leaf(arena, id, Walk::ToNamed, |id, ty| match ty {
            Type::Alias(_) | Type::Struct(_) => named.push(id),
            _ => variants.extend(leaf_variants(self.builtins, id, ty)),
        });

        let mut narrowed = false;
        let mut types = Vec::new();

        for id in named {
            let rebuilt = self.rebuild_named(arena, id);
            narrowed |= rebuilt.narrowed;
            types.extend(rebuilt.type_id);
        }

        let mut unnamed = Vec::new();

        for variant in variants {
            match &self.variants[&(variant, self.rhs_id)] {
                Outcome::Unchanged => unnamed.push(variant),
                Outcome::Removed => narrowed = true,
                Outcome::Narrowed(type_ids) => {
                    narrowed = true;
                    unnamed.extend(type_ids);
                }
            }
        }

        if !unnamed.is_empty() {
            types.push(union_of_parts(arena, unnamed));
        }

        // The members are nested rather than in one flat union, which holds the same values, but
        // subtracting from a flat one again can give another type if it's recursive
        let type_id = types
            .into_iter()
            .rev()
            .reduce(|rest, ty| arena.alloc(Type::Union(Union::new(vec![ty, rest]))));

        Rebuilt { type_id, narrowed }
    }

    /// Rebuilds an alias or struct around what's left of its inner type.
    fn rebuild_named(&mut self, arena: &mut Arena<Type>, id: TypeId) -> Rebuilt {
        let (Type::Alias(Alias { inner, .. }) | Type::Struct(Struct { inner, .. })) = arena[id]
        else {
            unreachable!();
        };

        let Rebuilt { type_id, narrowed } = self.rebuild(arena, inner);

        let type_id = type_id.map(|inner| match arena[id].clone() {
            // An alias is transparent, so once it's narrowed it's left out, rather than being
            // displayed by a name that no longer describes the type (such as `List<A | B>` for a
            // list that can't start with an `A`). It counts as narrowed if a variant was removed
            // or narrowed under it, even if another variant still covers those values (such as
            // `Int` in `Int | 5` minus `5`), which only changes how it's displayed.
            Type::Alias(_) if narrowed => inner,
            Type::Alias(alias) => arena.alloc(Type::Alias(Alias { inner, ..alias })),
            Type::Struct(ty) => self.rebuild_struct(arena, id, ty, inner),
            _ => unreachable!(),
        });

        Rebuilt { type_id, narrowed }
    }

    /// Rebuilds a struct around what's left of its inner type.
    ///
    /// A struct's pair can be split into several pairs (see `split_pair`), at any of the levels
    /// that its fields are read through. Its fields are read from a union of structs, but not
    /// through a union in a struct's inner type, so each pair gets its own copy of the struct. Past
    /// the limit, the pairs at each level are merged into one pair instead, which is only wider
    /// than it could be. The last level read through can be a union, but it's split as well, so
    /// that every copy is displayed the same way.
    fn rebuild_struct(
        &mut self,
        arena: &mut Arena<Type>,
        id: TypeId,
        ty: Struct,
        inner: TypeId,
    ) -> TypeId {
        let shape = ty.shape();

        let Some(inners) = spine_variants(arena, inner, &shape) else {
            let inner = merge_spine(arena, inner, &shape);
            let ty = ty.narrow(arena, self.builtins, inner);
            let merged = arena.alloc(Type::Struct(ty));

            self.merged_structs.push(MergedStruct {
                semantic: id,
                merged,
            });

            return merged;
        };

        if inners.len() == 1 {
            let ty = ty.narrow(arena, self.builtins, inner);
            return arena.alloc(Type::Struct(ty));
        }

        let copies = inners
            .into_iter()
            .map(|inner| {
                let ty = ty.clone().narrow(arena, self.builtins, inner);
                arena.alloc(Type::Struct(ty))
            })
            .collect();

        arena.alloc(Type::Union(Union::new(copies)))
    }
}

/// The most copies that a struct can be split into (see `spine_variants`).
pub const MAX_STRUCT_COPIES: usize = 64;

/// The alternatives of a struct's inner type with a single pair at each of the pairs in its shape
/// (the pairs that its fields are read through), or `None` if there are more than
/// `MAX_STRUCT_COPIES` of them.
fn spine_variants(arena: &mut Arena<Type>, id: TypeId, shape: &FieldShape) -> Option<Vec<TypeId>> {
    let FieldShape::Pair(first_shape, rest_shape) = shape else {
        return Some(vec![id]);
    };

    let variants = match arena[id].clone() {
        Type::Ref(inner) => return spine_variants(arena, inner, shape),
        Type::Alias(alias) => return spine_variants(arena, alias.inner, shape),
        Type::Union(union) => {
            let mut variants = Vec::new();

            for member in union.types {
                variants.extend(spine_variants(arena, member, shape)?);

                if variants.len() > MAX_STRUCT_COPIES {
                    return None;
                }
            }

            variants
        }
        Type::Pair(pair) => {
            let firsts = spine_variants(arena, pair.first, first_shape)?;
            let rests = spine_variants(arena, pair.rest, rest_shape)?;

            if firsts.len() == 1 && rests.len() == 1 {
                vec![id]
            } else if firsts.len() * rests.len() > MAX_STRUCT_COPIES {
                return None;
            } else {
                let mut variants = Vec::new();

                for &first in &firsts {
                    for &rest in &rests {
                        variants.push(arena.alloc(Type::Pair(Pair::new(first, rest))));
                    }
                }

                variants
            }
        }
        _ => vec![id],
    };

    Some(variants)
}

/// Merges the pairs at each of the pairs in a struct's shape into one pair, whose parts are the
/// unions of theirs. The result contains every value of the type, and can have its fields read
/// like the inner type of a struct.
fn merge_spine(arena: &mut Arena<Type>, id: TypeId, shape: &FieldShape) -> TypeId {
    let FieldShape::Pair(first_shape, rest_shape) = shape else {
        return id;
    };

    let pairs = extract_pairs_substituted(arena, id);

    if pairs.is_empty() {
        return id;
    }

    let first = union_of_parts(arena, pairs.iter().map(|pair| pair.first).collect());
    let first = merge_spine(arena, first, first_shape);
    let rest = union_of_parts(arena, pairs.iter().map(|pair| pair.rest).collect());
    let rest = merge_spine(arena, rest, rest_shape);
    arena.alloc(Type::Pair(Pair::new(first, rest)))
}

/// The variants of a type, with each one once, however many aliases and structs it's in.
fn variants_of(arena: &Arena<Type>, builtins: &BuiltinTypes, id: TypeId) -> Vec<TypeId> {
    let mut variants = Vec::new();

    for_each_leaf(arena, id, Walk::Leaves, |id, ty| {
        variants.extend(leaf_variants(builtins, id, ty));
    });

    variants
}

/// The variants that a leaf other than an alias or struct is made of.
fn leaf_variants(builtins: &BuiltinTypes, id: TypeId, ty: &Type) -> Vec<TypeId> {
    match ty {
        // Nothing is known about the values of a generic type, so it can't be split into narrower
        // variants. It's kept as is, and only removed if the target covers every possible value.
        Type::Unresolved | Type::Atom(_) | Type::Pair(_) | Type::Generic(_) => vec![id],
        Type::Never => Vec::new(),
        Type::Function(_) | Type::Any => vec![builtins.atom, builtins.recursive_any_pair],
        Type::Ref(_) | Type::Alias(_) | Type::Struct(_) | Type::Union(_) | Type::Apply(_) => {
            unreachable!()
        }
    }
}
