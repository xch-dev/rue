use crate::{TypeId, TypePath};

#[derive(Debug, Clone, Copy)]
pub struct Pair {
    pub first: TypeId,
    pub rest: TypeId,
}

impl Pair {
    pub fn new(first: TypeId, rest: TypeId) -> Self {
        Self { first, rest }
    }

    /// The part of the pair that the step leads to.
    pub fn part(self, step: TypePath) -> TypeId {
        match step {
            TypePath::First => self.first,
            TypePath::Rest => self.rest,
        }
    }
}
