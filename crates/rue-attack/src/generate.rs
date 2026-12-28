//! Makes solutions: values that match the parameter types, and ones that don't.

use crate::{
    AtomShape, Rng, Shape, ShapeId, Shapes, Value,
    value::{bytes_int, int_bytes},
};

/// How deep a generated value goes before every choice takes the shallowest way out.
const MAX_DEPTH: u32 = 6;

/// How many pairs a generated value is made of at most. A type can be far larger than any
/// solution: a struct of two of another struct of two, and so on, doubles with every step. What
/// doesn't fit is left out, as nil.
const MAX_PAIRS: u32 = 4096;

/// The atoms that generated values are made of. Values that are used again and again are what
/// lets two parts of a solution agree, such as an amount and the same amount in a hash.
#[derive(Debug, Clone, Default)]
pub struct Pool {
    /// Atoms of 32 bytes: hashes and ids.
    pub hashes: Vec<Vec<u8>>,
    /// The keys that the search made up for whoever provides the solution.
    pub attacker_keys: Vec<Vec<u8>>,
    /// The keys that the search made up for whoever creates the coin.
    pub owner_keys: Vec<Vec<u8>>,
    pub amounts: Vec<i128>,
}

/// Who a value is made for, which decides the keys that it's given.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Side {
    /// A curried value: whoever creates the coin chooses it.
    Owner,
    /// A value of the solution: whoever spends the coin chooses it.
    Attacker,
}

const SMALL: [i128; 12] = [0, 1, 2, 3, 5, 10, 50, 100, 101, 999, 1000, 1001];
const EXTREME: [i128; 6] = [
    -1,
    -1000,
    0x7fff_ffff,
    0x1_0000_0000,
    0x7fff_ffff_ffff_ffff,
    0x1_0000_0000_0000_0000,
];

#[derive(Debug)]
pub struct Generator<'a> {
    pub shapes: &'a Shapes,
    pub pool: Pool,
    pub rng: Rng,
    /// How many more pairs the value that's being made may have.
    pub pairs: u32,
}

impl Generator<'_> {
    /// A value of the shape, as far as [`MAX_PAIRS`] pairs go.
    pub fn typed(&mut self, shape: ShapeId, side: Side) -> Value {
        self.pairs = MAX_PAIRS;
        self.typed_at(shape, side, 0)
    }

    fn typed_at(&mut self, shape: ShapeId, side: Side, depth: u32) -> Value {
        match self.shapes.get(shape).clone() {
            Shape::Any => self.any(2),
            Shape::Never => Value::nil(),
            Shape::Atom(atom) => self.atom(&atom, side),
            Shape::Pair(first, rest) => {
                let Some(pairs) = self.pairs.checked_sub(1) else {
                    return Value::nil();
                };
                self.pairs = pairs;
                Value::pair(
                    self.typed_at(first, side, depth + 1),
                    self.typed_at(rest, side, depth + 1),
                )
            }
            Shape::Union(members) => {
                // Past the depth, only the members that end soonest, so that a list ends
                let left = MAX_DEPTH.saturating_sub(depth);
                let mut fitting: Vec<ShapeId> = members
                    .iter()
                    .copied()
                    .filter(|&member| self.shapes.depth(member) <= left)
                    .collect();
                if fitting.is_empty() {
                    let shallowest = members
                        .iter()
                        .map(|&member| self.shapes.depth(member))
                        .min();
                    fitting = members
                        .iter()
                        .copied()
                        .filter(|&member| Some(self.shapes.depth(member)) == shallowest)
                        .collect();
                }
                // Near the top, a member with parts more often than one without: a list of one
                // item or none says little about a puzzle that goes through it
                if depth < 3 && self.rng.chance(2, 3) {
                    let deeper: Vec<ShapeId> = fitting
                        .iter()
                        .copied()
                        .filter(|&member| self.shapes.depth(member) > 0)
                        .collect();
                    if !deeper.is_empty() {
                        fitting = deeper;
                    }
                }
                match self.rng.pick(&fitting) {
                    Some(&member) if self.shapes.is_finite(member) => {
                        self.typed_at(member, side, depth)
                    }
                    _ => Value::nil(),
                }
            }
            // A program that returns a value of the result's shape, whatever it's given
            Shape::Function(result) => {
                Value::pair(Value::int(1), self.typed_at(result, side, depth + 1))
            }
        }
    }

    fn atom(&mut self, atom: &AtomShape, side: Side) -> Value {
        match atom {
            AtomShape::Exact(bytes) => Value::atom(bytes.clone()),
            AtomShape::Bool => Value::int(i128::from(self.rng.chance(1, 2))),
            AtomShape::Int => Value::int(match side {
                // What's fixed when the coin is created is taken to be sensible: a share, a
                // limit or an interval that's a small positive number
                Side::Owner => 1 + self.rng.below(100) as i128,
                Side::Attacker => self.int(),
            }),
            AtomShape::PublicKey => {
                let keys = match side {
                    Side::Owner => &self.pool.owner_keys,
                    Side::Attacker => &self.pool.attacker_keys,
                };
                Value::atom(
                    self.rng
                        .pick(keys)
                        .cloned()
                        .unwrap_or_else(|| vec![0xc0; 48]),
                )
            }
            AtomShape::Signature => {
                // The point at infinity, which is a valid signature to parse
                let mut bytes = vec![0; 96];
                bytes[0] = 0xc0;
                Value::atom(bytes)
            }
            AtomShape::Bytes(Some(32)) => Value::atom(self.hash()),
            AtomShape::Bytes(Some(length)) => Value::atom(self.rng.bytes(*length)),
            AtomShape::String => {
                let length = self.rng.below(6);
                Value::atom(
                    (0..length)
                        .map(|_| b'a' + self.rng.below(26) as u8)
                        .collect::<Vec<u8>>(),
                )
            }
            AtomShape::Bytes(None) | AtomShape::Any => match self.rng.below(4) {
                0 => Value::nil(),
                1 => Value::atom(self.hash()),
                2 => Value::int(self.int()),
                _ => {
                    let length = 1 + self.rng.below(4);
                    Value::atom(self.rng.bytes(length))
                }
            },
        }
    }

    fn int(&mut self) -> i128 {
        match self.rng.below(20) {
            0..=8 => *self.rng.pick(&SMALL).unwrap(),
            9..=13 => self
                .rng
                .pick(&self.pool.amounts)
                .copied()
                .unwrap_or_default(),
            14..=17 => self.rng.below(2000) as i128,
            _ => *self.rng.pick(&EXTREME).unwrap(),
        }
    }

    fn hash(&mut self) -> Vec<u8> {
        if self.pool.hashes.is_empty() || self.rng.chance(1, 8) {
            self.rng.bytes(32)
        } else {
            self.rng.pick(&self.pool.hashes).cloned().unwrap()
        }
    }

    /// A value of no particular shape.
    pub fn any(&mut self, depth: u32) -> Value {
        if depth == 0 || self.rng.chance(3, 5) {
            self.atom(&AtomShape::Any, Side::Attacker)
        } else {
            Value::pair(self.any(depth - 1), self.any(depth - 1))
        }
    }

    /// The value with one part of it made again to its shape, so that the rest stays as it was:
    /// what changes one field of a solution and nothing else.
    pub fn retype(&mut self, value: &Value, shape: ShapeId) -> Value {
        if let Value::Pair(first, rest) = value
            && self.rng.chance(3, 4)
            && let Some((first_shape, rest_shape)) = self.pair_shape(shape, 0)
        {
            return if self.rng.chance(1, 2) {
                Value::pair(self.retype(first, first_shape), rest.as_ref().clone())
            } else {
                Value::pair(first.as_ref().clone(), self.retype(rest, rest_shape))
            };
        }
        self.typed(shape, Side::Attacker)
    }

    /// The shapes of the parts of a pair of the shape, looking through unions for the first
    /// member that is one.
    fn pair_shape(&self, shape: ShapeId, hops: u32) -> Option<(ShapeId, ShapeId)> {
        if hops > 16 {
            return None;
        }
        match self.shapes.get(shape) {
            Shape::Pair(first, rest) => Some((*first, *rest)),
            Shape::Union(members) => members
                .iter()
                .find_map(|&member| self.pair_shape(member, hops + 1)),
            _ => None,
        }
    }

    /// The value with one part of it replaced by something that its type doesn't allow, or that
    /// the puzzle may not expect: the malformed solutions.
    pub fn malform(&mut self, value: &Value) -> Value {
        let target = self.rng.below(value.size());
        let mut index = 0;
        self.malform_at(value, target, &mut index)
    }

    fn malform_at(&mut self, value: &Value, target: usize, index: &mut usize) -> Value {
        let here = *index;
        *index += 1;
        if here == target {
            return self.replacement(value);
        }
        match value {
            Value::Atom(_) => value.clone(),
            Value::Pair(first, rest) => {
                // Only the part that holds the target is rebuilt
                let first_size = first.size();
                if target <= here + first_size {
                    Value::pair(self.malform_at(first, target, index), rest.as_ref().clone())
                } else {
                    *index += first_size;
                    Value::pair(first.as_ref().clone(), self.malform_at(rest, target, index))
                }
            }
        }
    }

    fn replacement(&mut self, value: &Value) -> Value {
        match value {
            Value::Atom(bytes) => {
                let number = bytes_int(bytes);
                match (self.rng.below(12), number) {
                    (0, _) => Value::nil(),
                    // A zero that isn't the empty atom, and a number with a leading zero
                    (1, _) => Value::atom([0]),
                    (2, _) => Value::atom([&[0][..], bytes.as_slice()].concat()),
                    (3, Some(number)) => Value::int(number.wrapping_add(1)),
                    (4, Some(number)) => Value::int(number.wrapping_sub(1)),
                    (5, Some(number)) => Value::int(number.wrapping_neg()),
                    (6, Some(number)) => Value::int(number.wrapping_mul(2)),
                    (7, _) => Value::int(*self.rng.pick(&EXTREME).unwrap()),
                    // A pair where an atom is expected
                    (8, _) => Value::pair(value.clone(), Value::nil()),
                    // One byte shorter or longer than it should be
                    (9, _) if !bytes.is_empty() => Value::atom(&bytes[1..]),
                    (10, _) => Value::atom([bytes.as_slice(), &[1][..]].concat()),
                    // Another atom of the same kind
                    _ => match bytes.len() {
                        32 => Value::atom(self.hash()),
                        48 => self.atom(&AtomShape::PublicKey, Side::Attacker),
                        _ => Value::atom(int_bytes(self.int())),
                    },
                }
            }
            Value::Pair(first, rest) => match self.rng.below(7) {
                // An atom where a pair is expected
                0 => Value::nil(),
                1 => Value::int(1),
                // An item less, an item twice, the two parts swapped
                2 => rest.as_ref().clone(),
                3 => first.as_ref().clone(),
                4 => Value::pair(first.as_ref().clone(), value.clone()),
                5 => Value::pair(rest.as_ref().clone(), first.as_ref().clone()),
                // Something after the end of a list
                _ => {
                    let (items, end) = value.items();
                    let extra = self.any(1);
                    Value::list_with_end(items.into_iter().cloned().chain([extra]), end.clone())
                }
            },
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn generator(shapes: &Shapes) -> Generator<'_> {
        Generator {
            shapes,
            pool: Pool::default(),
            rng: Rng::new(1),
            pairs: 0,
        }
    }

    #[test]
    fn a_malformed_value_differs_in_one_place() {
        let shapes = Shapes::default();
        let mut generator = generator(&shapes);
        let value = Value::list([Value::int(1), Value::atom([5; 32]), Value::int(1000)]);
        let mut changed = 0;
        for _ in 0..200 {
            if generator.malform(&value) != value {
                changed += 1;
            }
        }
        // A replacement can be the same value by chance, but rarely
        assert!(changed > 150, "{changed}");
    }

    #[test]
    fn a_value_of_a_type_that_doubles_with_every_step_stays_small() {
        // A pair of two of the shape before it, twenty times over: a million pairs
        let mut shapes = Shapes::default();
        let mut shape = shapes.add(Shape::Atom(AtomShape::Int));
        for _ in 0..20 {
            shape = shapes.add(Shape::Pair(shape, shape));
        }
        let mut generator = generator(&shapes);
        let value = generator.typed(shape, Side::Attacker);
        let pairs = (value.size() - 1) / 2;
        assert_eq!(pairs, MAX_PAIRS as usize);
        // And the next value has all of the pairs again
        assert_eq!(generator.typed(shape, Side::Attacker).size(), value.size());
    }

    #[test]
    fn values_of_no_shape_end() {
        let shapes = Shapes::default();
        let mut generator = generator(&shapes);
        for _ in 0..100 {
            assert!(generator.any(3).size() <= 15);
        }
    }
}
