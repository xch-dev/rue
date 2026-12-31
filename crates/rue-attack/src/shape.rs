//! What the values of a type look like, which is all that generating them needs: the types of an
//! entrypoint's parameters, lowered once so that the search doesn't need the compiler afterwards.

use std::collections::{HashMap, HashSet};

use rue_hir::Database;
use rue_types::{AtomRestriction, AtomSemantic, Type, TypeId};

use crate::Value;

pub type ShapeId = usize;

/// The depth of a shape whose values can't be finite, such as a pair that holds itself.
const ENDLESS: u32 = u32::MAX;

/// How many shapes a match looks at, and how deep it goes, before it gives up. A union of
/// unions can come back to itself, and one of pairs that begin alike is tried member by member.
const MATCH_STEPS: u32 = 1 << 20;
const MATCH_DEPTH: u32 = 1024;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Shape {
    /// Any value at all: `Any`, a generic type, or a type that didn't resolve.
    Any,
    /// No value. One is still needed where a parameter has this type, so nil is used.
    Never,
    Atom(AtomShape),
    Pair(ShapeId, ShapeId),
    /// One of the shapes. Aliases, structs and references are unions of one.
    Union(Vec<ShapeId>),
    /// A program, whose result has the shape.
    Function(ShapeId),
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum AtomShape {
    Any,
    /// Bytes, of the length if there is one.
    Bytes(Option<usize>),
    Int,
    Bool,
    String,
    PublicKey,
    Signature,
    /// Exactly these bytes, such as the discriminant of an enum variant.
    Exact(Vec<u8>),
}

impl AtomShape {
    /// Whether an atom of these bytes is one of the shape's.
    fn matches(&self, bytes: &[u8]) -> bool {
        match self {
            Self::Any | Self::Bytes(None) | Self::Int | Self::String => true,
            Self::Bytes(Some(length)) => bytes.len() == *length,
            Self::Bool => bytes.is_empty() || bytes == [1],
            Self::PublicKey => bytes.len() == 48,
            Self::Signature => bytes.len() == 96,
            Self::Exact(exact) => bytes == exact.as_slice(),
        }
    }
}

/// The shapes of the types that were lowered.
#[derive(Debug, Clone, Default)]
pub struct Shapes {
    nodes: Vec<Shape>,
    /// How deep the shallowest value of each shape is.
    depths: Vec<u32>,
}

impl Shapes {
    pub fn get(&self, id: ShapeId) -> &Shape {
        &self.nodes[id]
    }

    /// How many pairs deep the shallowest value of the shape is.
    pub fn depth(&self, id: ShapeId) -> u32 {
        self.depths[id]
    }

    /// Whether the shape has values that end. A type such as `type Endless = (Int, Endless)`
    /// doesn't.
    pub fn is_finite(&self, id: ShapeId) -> bool {
        self.depths[id] != ENDLESS
    }

    /// The shape of the type.
    pub fn lower(&mut self, db: &mut Database, ty: TypeId) -> ShapeId {
        // Once for the whole type, which leaves no application in it
        let ty = rue_types::substitute(db.types_mut(), ty);
        let id = self.lower_type(db, ty, &mut HashMap::new());
        self.measure();
        id
    }

    /// Whether the value is one of the shape's: an atom where the shape has one, of the length
    /// or the bytes that it asks for, and a pair where it has a pair.
    ///
    /// It errs on the side of no. Nothing matches [`Shape::Never`]. A function matches only as
    /// [`Generator::typed`](crate::Generator::typed) writes one, a quoted value of the result's
    /// shape, since what any other program returns isn't known without running it. And a match
    /// that goes on for too long is given up as none.
    pub fn matches(&self, id: ShapeId, value: &Value) -> bool {
        let mut steps = MATCH_STEPS;
        self.matches_at(id, value, MATCH_DEPTH, &mut steps)
    }

    fn matches_at(&self, id: ShapeId, value: &Value, depth: u32, steps: &mut u32) -> bool {
        let (Some(depth), Some(left)) = (depth.checked_sub(1), steps.checked_sub(1)) else {
            return false;
        };
        *steps = left;
        match (self.get(id), value) {
            (Shape::Any, _) => true,
            (Shape::Atom(atom), Value::Atom(bytes)) => atom.matches(bytes),
            (Shape::Pair(first, rest), Value::Pair(first_value, rest_value)) => {
                self.matches_at(*first, first_value, depth, steps)
                    && self.matches_at(*rest, rest_value, depth, steps)
            }
            (Shape::Union(members), _) => members
                .iter()
                .any(|&member| self.matches_at(member, value, depth, steps)),
            (Shape::Function(result), Value::Pair(quote, quoted)) => {
                **quote == Value::int(1) && self.matches_at(*result, quoted, depth, steps)
            }
            (Shape::Never | Shape::Atom(_) | Shape::Pair(..) | Shape::Function(_), _) => false,
        }
    }

    /// Whether the shape has the same values as one of other shapes, by how it's written: the
    /// names of aliases, structs and fields don't matter, nor how a union is nested, but the order
    /// of its members does.
    pub fn is_same(&self, id: ShapeId, others: &Self, other: ShapeId) -> bool {
        // A pair of shapes that comes around again is the same if everything else is
        let mut seen = HashSet::new();
        let mut left_to_check = vec![(id, other)];

        while let Some((id, other)) = left_to_check.pop() {
            if !seen.insert((id, other)) {
                continue;
            }
            let (members, other_members) = (self.members(id), others.members(other));
            if members.len() != other_members.len() {
                return false;
            }
            for (member, other) in members.into_iter().zip(other_members) {
                match (self.get(member), others.get(other)) {
                    (Shape::Any, Shape::Any) | (Shape::Never, Shape::Never) => {}
                    (Shape::Atom(atom), Shape::Atom(other)) if atom == other => {}
                    (&Shape::Pair(first, rest), &Shape::Pair(other_first, other_rest)) => {
                        left_to_check.extend([(first, other_first), (rest, other_rest)]);
                    }
                    (&Shape::Function(result), &Shape::Function(other)) => {
                        left_to_check.push((result, other));
                    }
                    _ => return false,
                }
            }
        }

        true
    }

    /// The shapes that the shape is one of, looking through unions: only itself, if it isn't one.
    fn members(&self, id: ShapeId) -> Vec<ShapeId> {
        let mut members = Vec::new();
        let mut seen = HashSet::new();
        let mut stack = vec![id];
        while let Some(id) = stack.pop() {
            if !seen.insert(id) {
                continue;
            }
            if let Shape::Union(inner) = self.get(id) {
                stack.extend(inner.iter().rev());
            } else {
                members.push(id);
            }
        }
        members
    }

    fn alloc(&mut self, shape: Shape) -> ShapeId {
        self.nodes.push(shape);
        self.nodes.len() - 1
    }

    /// Adds a shape that's written out, for a caller that has no compiler, such as a test.
    pub fn add(&mut self, shape: Shape) -> ShapeId {
        let id = self.alloc(shape);
        self.measure();
        id
    }

    fn lower_type(
        &mut self,
        db: &Database,
        ty: TypeId,
        seen: &mut HashMap<TypeId, ShapeId>,
    ) -> ShapeId {
        if let Some(&id) = seen.get(&ty) {
            return id;
        }

        // A type that holds itself, such as a list, finds this entry when it comes around
        let id = self.alloc(Shape::Never);
        seen.insert(ty, id);

        let shape = rue_types::grow_stack(|| match db.ty(ty).clone() {
            Type::Unresolved | Type::Generic(_) | Type::Any | Type::Apply(_) => Shape::Any,
            Type::Never => Shape::Never,
            Type::Ref(inner) => Shape::Union(vec![self.lower_type(db, inner, seen)]),
            Type::Alias(alias) => Shape::Union(vec![self.lower_type(db, alias.inner, seen)]),
            Type::Struct(ty) => Shape::Union(vec![self.lower_type(db, ty.inner, seen)]),
            Type::Atom(atom) => Shape::Atom(match (atom.semantic, atom.restriction) {
                (_, Some(AtomRestriction::Value(value))) => AtomShape::Exact(value.into_owned()),
                (AtomSemantic::Any, _) => AtomShape::Any,
                (AtomSemantic::Int, _) => AtomShape::Int,
                (AtomSemantic::Bool, _) => AtomShape::Bool,
                (AtomSemantic::String, _) => AtomShape::String,
                (AtomSemantic::PublicKey, _) => AtomShape::PublicKey,
                (AtomSemantic::Signature, _) => AtomShape::Signature,
                (_, Some(AtomRestriction::Length(length))) => AtomShape::Bytes(Some(length)),
                (_, None) => AtomShape::Bytes(None),
            }),
            Type::Pair(pair) => Shape::Pair(
                self.lower_type(db, pair.first, seen),
                self.lower_type(db, pair.rest, seen),
            ),
            Type::Union(union) => Shape::Union(
                union
                    .types
                    .iter()
                    .map(|&member| self.lower_type(db, member, seen))
                    .collect(),
            ),
            Type::Function(function) => Shape::Function(self.lower_type(db, function.ret, seen)),
        });

        self.nodes[id] = shape;
        id
    }

    /// Works out how deep the shallowest value of every shape is, by repeating until nothing
    /// changes: a union is as shallow as its shallowest member, which may be one that's defined
    /// after it.
    fn measure(&mut self) {
        self.depths = vec![ENDLESS; self.nodes.len()];
        loop {
            let mut changed = false;
            for id in 0..self.nodes.len() {
                let depth = match &self.nodes[id] {
                    Shape::Any | Shape::Never | Shape::Atom(_) => 0,
                    Shape::Pair(first, rest) => self.depths[*first]
                        .max(self.depths[*rest])
                        .saturating_add(1),
                    Shape::Union(members) => members
                        .iter()
                        .map(|&member| self.depths[member])
                        .min()
                        .unwrap_or(0),
                    Shape::Function(result) => self.depths[*result].saturating_add(1),
                };
                if depth < self.depths[id] {
                    self.depths[id] = depth;
                    changed = true;
                }
            }
            if !changed {
                break;
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn atom(shapes: &mut Shapes, atom: AtomShape) -> ShapeId {
        shapes.add(Shape::Atom(atom))
    }

    #[test]
    fn an_atom_matches_by_its_length_or_its_bytes() {
        let mut shapes = Shapes::default();
        let int = atom(&mut shapes, AtomShape::Int);
        let bool = atom(&mut shapes, AtomShape::Bool);
        let hash = atom(&mut shapes, AtomShape::Bytes(Some(32)));
        let key = atom(&mut shapes, AtomShape::PublicKey);
        let signature = atom(&mut shapes, AtomShape::Signature);
        let exact = atom(&mut shapes, AtomShape::Exact(vec![2]));
        let pair = Value::pair(Value::int(1), Value::nil());

        // Any atom is an integer, even one with a leading zero, and no pair is
        assert!(shapes.matches(int, &Value::int(-1000)));
        assert!(shapes.matches(int, &Value::atom([0, 0, 7])));
        assert!(!shapes.matches(int, &pair));

        assert!(shapes.matches(bool, &Value::nil()));
        assert!(shapes.matches(bool, &Value::int(1)));
        assert!(!shapes.matches(bool, &Value::int(2)));
        assert!(!shapes.matches(bool, &Value::atom([0])));

        assert!(shapes.matches(hash, &Value::atom([5; 32])));
        assert!(!shapes.matches(hash, &Value::atom([5; 31])));
        assert!(shapes.matches(key, &Value::atom([5; 48])));
        assert!(!shapes.matches(key, &Value::atom([5; 49])));
        assert!(shapes.matches(signature, &Value::atom([5; 96])));
        assert!(!shapes.matches(signature, &Value::atom([5; 48])));

        assert!(shapes.matches(exact, &Value::int(2)));
        assert!(!shapes.matches(exact, &Value::int(3)));
        assert!(!shapes.matches(exact, &pair));
    }

    #[test]
    fn a_list_matches_at_any_length_and_not_past_its_end() {
        // nil | (Int, itself)
        let mut shapes = Shapes::default();
        let int = atom(&mut shapes, AtomShape::Int);
        let nil = atom(&mut shapes, AtomShape::Exact(Vec::new()));
        let list = shapes.add(Shape::Union(vec![nil]));
        let item = shapes.add(Shape::Pair(int, list));
        shapes.nodes[list] = Shape::Union(vec![nil, item]);

        assert!(shapes.matches(list, &Value::nil()));
        assert!(shapes.matches(list, &Value::list((0..500).map(Value::int))));
        // An item that's a pair, and an end that isn't nil
        assert!(!shapes.matches(
            list,
            &Value::list([Value::int(1), Value::pair(Value::int(2), Value::nil())])
        ));
        assert!(!shapes.matches(list, &Value::list_with_end([Value::int(1)], Value::int(2))));
        // A list that's longer than a match goes deep is given up
        assert!(!shapes.matches(list, &Value::list((0..5000).map(Value::int))));
    }

    #[test]
    fn anything_matches_any_and_nothing_matches_never() {
        let mut shapes = Shapes::default();
        let any = shapes.add(Shape::Any);
        let never = shapes.add(Shape::Never);
        let both = shapes.add(Shape::Pair(any, never));
        let value = Value::pair(Value::int(1), Value::nil());

        assert!(shapes.matches(any, &value));
        assert!(shapes.matches(any, &Value::nil()));
        assert!(!shapes.matches(never, &Value::nil()));
        assert!(!shapes.matches(both, &value));
    }

    #[test]
    fn a_function_matches_as_it_is_generated() {
        let mut shapes = Shapes::default();
        let int = atom(&mut shapes, AtomShape::Int);
        let function = shapes.add(Shape::Function(int));

        assert!(shapes.matches(function, &Value::pair(Value::int(1), Value::int(7))));
        // Another program, and a quoted value that isn't of the result's shape
        assert!(!shapes.matches(function, &Value::pair(Value::int(2), Value::int(7))));
        assert!(!shapes.matches(
            function,
            &Value::pair(Value::int(1), Value::pair(Value::int(7), Value::nil()))
        ));
        assert!(!shapes.matches(function, &Value::nil()));
    }

    #[test]
    fn the_same_shape_is_found_across_different_shapes() {
        // nil | (item, itself), with the item and the list wrapped in as many unions of one
        let list_of = |item: AtomShape, wrapped: usize| {
            let mut shapes = Shapes::default();
            let mut item = atom(&mut shapes, item);
            for _ in 0..wrapped {
                item = shapes.add(Shape::Union(vec![item]));
            }
            let nil = atom(&mut shapes, AtomShape::Exact(Vec::new()));
            let mut list = shapes.add(Shape::Never);
            let pair = shapes.add(Shape::Pair(item, list));
            shapes.nodes[list] = Shape::Union(vec![nil, pair]);
            for _ in 0..wrapped {
                list = shapes.add(Shape::Union(vec![list]));
            }
            (shapes, list)
        };
        let (ints, int_list) = list_of(AtomShape::Int, 0);
        let (wrapped, wrapped_list) = list_of(AtomShape::Int, 3);
        let (bools, bool_list) = list_of(AtomShape::Bool, 0);

        assert!(ints.is_same(int_list, &wrapped, wrapped_list));
        assert!(wrapped.is_same(wrapped_list, &ints, int_list));
        assert!(!ints.is_same(int_list, &bools, bool_list));
        assert!(!bools.is_same(bool_list, &wrapped, wrapped_list));

        // Another number of members, and another kind of shape
        let mut shapes = Shapes::default();
        let int = atom(&mut shapes, AtomShape::Int);
        let any = shapes.add(Shape::Any);
        let function = shapes.add(Shape::Function(int));
        assert!(!ints.is_same(int_list, &shapes, int));
        assert!(!shapes.is_same(any, &shapes, int));
        assert!(!shapes.is_same(function, &shapes, int));
        assert!(shapes.is_same(function, &shapes, function));
    }

    #[test]
    fn a_union_that_holds_itself_ends() {
        let mut shapes = Shapes::default();
        let int = atom(&mut shapes, AtomShape::Int);
        let union = shapes.add(Shape::Union(Vec::new()));
        shapes.nodes[union] = Shape::Union(vec![union, int]);
        let endless = shapes.add(Shape::Union(Vec::new()));
        shapes.nodes[endless] = Shape::Union(vec![endless, endless]);

        assert!(!shapes.matches(union, &Value::pair(Value::nil(), Value::nil())));
        assert!(!shapes.matches(endless, &Value::nil()));
    }
}
