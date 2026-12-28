//! What the values of a type look like, which is all that generating them needs: the types of an
//! entrypoint's parameters, lowered once so that the search doesn't need the compiler afterwards.

use std::collections::HashMap;

use rue_hir::Database;
use rue_types::{AtomRestriction, AtomSemantic, Type, TypeId};

pub type ShapeId = usize;

/// The depth of a shape whose values can't be finite, such as a pair that holds itself.
const ENDLESS: u32 = u32::MAX;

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

    fn alloc(&mut self, shape: Shape) -> ShapeId {
        self.nodes.push(shape);
        self.nodes.len() - 1
    }

    /// Adds a shape that's written out, for a test that needs no compiler.
    #[cfg(test)]
    pub(crate) fn add(&mut self, shape: Shape) -> ShapeId {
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
