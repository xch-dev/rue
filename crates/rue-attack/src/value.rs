//! CLVM values as plain trees, which are easier to generate, change and compare than nodes in an
//! allocator.

use std::{
    cmp::Ordering,
    hash::{Hash, Hasher},
    mem,
    rc::Rc,
};

use clvmr::{Allocator, NodePtr, SExp, error::EvalErr};

/// The most nodes of a program's output that are read. A longer output is treated as a spend that
/// fails, since no block has room for its conditions.
pub const MAX_NODES: usize = 200_000;

/// The most bytes of atoms of a program's output that are read. An atom that the output has in
/// many places is one atom to the program and to the chain, and it's copied here for every
/// place: without this, an output of a few thousand pairs can take gigabytes.
pub const MAX_BYTES: usize = 2_000_000;

/// What's left of the size that a value may have while it's read.
struct Budget {
    nodes: usize,
    bytes: usize,
}

/// How much of a value was read, whether all of it or as far as its limits go.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Read {
    /// Its atoms and pairs.
    pub nodes: usize,
    /// The bytes of its atoms.
    pub bytes: usize,
}

/// The deepest that a value may be nested by its first parts: a list in a list in a list. A
/// deeper output is treated like one that's too large. What walks a value loops over the rest of
/// a pair and recurses on its first part, so this is what bounds the stack that it needs, and no
/// conditions come close to it.
pub const MAX_NESTING: usize = 512;

/// A CLVM value: an atom, or a pair of values.
///
/// Comparing, hashing and dropping a value are written out below instead of derived, because
/// what's derived handles the rest of a pair by a call inside of the call for the pair: a list
/// of 100,000 items then needs more stack than a thread may have.
#[derive(Debug, Clone)]
pub enum Value {
    Atom(Vec<u8>),
    Pair(Rc<Value>, Rc<Value>),
}

impl PartialEq for Value {
    fn eq(&self, other: &Self) -> bool {
        let (mut left, mut right) = (self, other);
        loop {
            match (left, right) {
                (Self::Atom(left), Self::Atom(right)) => return left == right,
                (Self::Pair(left_first, left_rest), Self::Pair(right_first, right_rest)) => {
                    if left_first != right_first {
                        return false;
                    }
                    // Two lists that were made from one share their ends
                    if Rc::ptr_eq(left_rest, right_rest) {
                        return true;
                    }
                    left = left_rest;
                    right = right_rest;
                }
                _ => return false,
            }
        }
    }
}

impl Eq for Value {}

impl Hash for Value {
    fn hash<H: Hasher>(&self, state: &mut H) {
        let mut current = self;
        loop {
            match current {
                Self::Atom(bytes) => {
                    state.write_u8(0);
                    bytes.hash(state);
                    return;
                }
                Self::Pair(first, rest) => {
                    state.write_u8(1);
                    first.hash(state);
                    current = rest;
                }
            }
        }
    }
}

impl Ord for Value {
    /// An atom comes before a pair, atoms are in the order of their bytes, and pairs in the
    /// order of their first parts and then of their rests.
    fn cmp(&self, other: &Self) -> Ordering {
        let (mut left, mut right) = (self, other);
        loop {
            match (left, right) {
                (Self::Atom(left), Self::Atom(right)) => return left.cmp(right),
                (Self::Atom(_), Self::Pair(..)) => return Ordering::Less,
                (Self::Pair(..), Self::Atom(_)) => return Ordering::Greater,
                (Self::Pair(left_first, left_rest), Self::Pair(right_first, right_rest)) => {
                    let first = left_first.cmp(right_first);
                    if first != Ordering::Equal {
                        return first;
                    }
                    left = left_rest;
                    right = right_rest;
                }
            }
        }
    }
}

impl PartialOrd for Value {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Drop for Value {
    fn drop(&mut self) {
        let Self::Pair(first, rest) = self else {
            return;
        };
        // The rest is taken out of each pair before the pair is dropped, so that it's dropped
        // here, in this loop. A pair can't be left without a rest, so it's left with its first
        // part twice, which is the sign that there's nothing more to take
        if Rc::ptr_eq(first, rest) {
            return;
        }
        let mut next = mem::replace(rest, Rc::clone(first));
        // A rest that something else holds as well stays
        while let Some(mut value) = Rc::into_inner(next) {
            let Self::Pair(first, rest) = &mut value else {
                break;
            };
            next = mem::replace(rest, Rc::clone(first));
        }
    }
}

impl Value {
    pub fn nil() -> Self {
        Self::Atom(Vec::new())
    }

    pub fn atom(bytes: impl Into<Vec<u8>>) -> Self {
        Self::Atom(bytes.into())
    }

    /// The atom of an integer, in the shortest form, which is the only one that CLVM's operators
    /// produce.
    pub fn int(value: i128) -> Self {
        Self::Atom(int_bytes(value))
    }

    pub fn pair(first: Self, rest: Self) -> Self {
        Self::Pair(Rc::new(first), Rc::new(rest))
    }

    /// A list of the items that ends in nil.
    pub fn list(items: impl IntoIterator<Item = Self>) -> Self {
        Self::list_with_end(items, Self::nil())
    }

    /// A list of the items that ends in `end` instead of nil.
    pub fn list_with_end(items: impl IntoIterator<Item = Self>, end: Self) -> Self {
        let items: Vec<Self> = items.into_iter().collect();
        items
            .into_iter()
            .rev()
            .fold(end, |rest, first| Self::pair(first, rest))
    }

    pub fn as_atom(&self) -> Option<&[u8]> {
        match self {
            Self::Atom(bytes) => Some(bytes),
            Self::Pair(..) => None,
        }
    }

    pub fn is_nil(&self) -> bool {
        matches!(self, Self::Atom(bytes) if bytes.is_empty())
    }

    /// The items of the list, and what it ends in (nil, for a proper list).
    pub fn items(&self) -> (Vec<&Self>, &Self) {
        let mut items = Vec::new();
        let mut current = self;
        while let Self::Pair(first, rest) = current {
            items.push(first.as_ref());
            current = rest.as_ref();
        }
        (items, current)
    }

    /// How many atoms and pairs the value is made of.
    pub fn size(&self) -> usize {
        let mut size = 0;
        let mut stack = vec![self];
        while let Some(value) = stack.pop() {
            size += 1;
            if let Self::Pair(first, rest) = value {
                stack.push(first);
                stack.push(rest);
            }
        }
        size
    }

    /// How deep the value is nested by its first parts. An atom isn't nested at all, and a list
    /// is one deeper than its deepest item.
    pub fn nesting(&self) -> usize {
        let mut deepest = 0;
        let mut stack = vec![(self, 0)];
        while let Some((value, depth)) = stack.pop() {
            deepest = deepest.max(depth);
            if let Self::Pair(first, rest) = value {
                stack.push((first, depth + 1));
                stack.push((rest, depth));
            }
        }
        deepest
    }

    /// The part at the position, counting the value itself as 0, then its first part and
    /// everything in it, then its rest: `None` if the value is made of fewer parts.
    pub fn part(&self, position: usize) -> Option<&Self> {
        let mut current = self;
        let mut left = position;
        // A loop, like every walk along the rest of a pair: a list can be as long as a value
        // has nodes, and a call for every item would need more stack than there is
        while left > 0 {
            let Self::Pair(first, rest) = current else {
                return None;
            };
            let first_size = first.size();
            if left <= first_size {
                current = first;
                left -= 1;
            } else {
                current = rest;
                left -= 1 + first_size;
            }
        }
        Some(current)
    }

    /// The value with the part at the position replaced, or the value as it is if it has no
    /// such part. Only the pairs on the way to the part are made again, and the rest is shared.
    #[must_use]
    pub fn with_part(&self, position: usize, with: Self) -> Self {
        // The pairs on the way down, and whether the way goes on in the first part
        let mut path: Vec<(&Rc<Self>, &Rc<Self>, bool)> = Vec::new();
        let mut current = self;
        let mut left = position;
        while left > 0 {
            let Self::Pair(first, rest) = current else {
                return self.clone();
            };
            let first_size = first.size();
            if left <= first_size {
                path.push((first, rest, true));
                current = first;
                left -= 1;
            } else {
                path.push((first, rest, false));
                current = rest;
                left -= 1 + first_size;
            }
        }
        path.into_iter()
            .rev()
            .fold(with, |part, (first, rest, in_first)| {
                if in_first {
                    Self::Pair(Rc::new(part), Rc::clone(rest))
                } else {
                    Self::Pair(Rc::clone(first), Rc::new(part))
                }
            })
    }

    /// Roughly how many bytes the value takes in memory: 64 for every atom and pair, and the
    /// bytes of its atoms. Parts that it shares with another value count for both.
    pub fn weight(&self) -> usize {
        let mut weight = 0;
        let mut stack = vec![self];
        while let Some(value) = stack.pop() {
            weight += 64;
            match value {
                Self::Atom(bytes) => weight += bytes.len(),
                Self::Pair(first, rest) => {
                    stack.push(first);
                    stack.push(rest);
                }
            }
        }
        weight
    }

    /// Every atom of the value.
    pub fn atoms(&self) -> Vec<&[u8]> {
        let mut atoms = Vec::new();
        let mut stack = vec![self];
        while let Some(value) = stack.pop() {
            match value {
                Self::Atom(bytes) => atoms.push(bytes.as_slice()),
                Self::Pair(first, rest) => {
                    stack.push(rest);
                    stack.push(first);
                }
            }
        }
        atoms
    }

    /// Allocates the value.
    pub fn to_node(&self, allocator: &mut Allocator) -> Result<NodePtr, EvalErr> {
        // Lists are long and items are shallow, so the rest of a pair is walked in a loop and
        // only the first part recurses
        let mut firsts = Vec::new();
        let mut current = self;
        while let Self::Pair(first, rest) = current {
            firsts.push(first.to_node(allocator)?);
            current = rest;
        }
        let Self::Atom(bytes) = current else {
            unreachable!()
        };
        let mut node = allocator.new_atom(bytes)?;
        for first in firsts.into_iter().rev() {
            node = allocator.new_pair(first, node)?;
        }
        Ok(node)
    }

    /// Reads the value at a node, or `None` if it's made of more than [`MAX_NODES`] nodes, its
    /// atoms are more than [`MAX_BYTES`] bytes together, or it's nested deeper than
    /// [`MAX_NESTING`].
    pub fn from_node(allocator: &Allocator, node: NodePtr) -> Option<Self> {
        Self::from_node_measured(allocator, node).0
    }

    /// The same, with how much was read: of a value that isn't read to its end, what was read
    /// before that showed.
    pub fn from_node_measured(allocator: &Allocator, node: NodePtr) -> (Option<Self>, Read) {
        let mut budget = Budget {
            nodes: MAX_NODES,
            bytes: MAX_BYTES,
        };
        let value = Self::read(allocator, node, &mut budget, MAX_NESTING);
        let read = Read {
            nodes: MAX_NODES - budget.nodes,
            bytes: MAX_BYTES - budget.bytes,
        };
        (value, read)
    }

    fn read(
        allocator: &Allocator,
        node: NodePtr,
        budget: &mut Budget,
        nesting: usize,
    ) -> Option<Self> {
        let mut firsts = Vec::new();
        let mut current = node;
        loop {
            budget.nodes = budget.nodes.checked_sub(1)?;
            match allocator.sexp(current) {
                SExp::Pair(first, rest) => {
                    firsts.push(Self::read(
                        allocator,
                        first,
                        budget,
                        nesting.checked_sub(1)?,
                    )?);
                    current = rest;
                }
                SExp::Atom => break,
            }
        }
        budget.bytes = budget.bytes.checked_sub(allocator.atom_len(current))?;
        let mut value = Self::Atom(allocator.atom(current).as_ref().to_vec());
        for first in firsts.into_iter().rev() {
            value = Self::pair(first, value);
        }
        Some(value)
    }
}

/// The shortest two's complement form of the integer, most significant byte first, which is how
/// CLVM writes it. Zero is the empty atom.
pub fn int_bytes(value: i128) -> Vec<u8> {
    if value == 0 {
        return Vec::new();
    }
    let bytes = value.to_be_bytes();
    let mut start = 0;
    // A leading byte is redundant if it only repeats the sign of the byte after it
    while start + 1 < bytes.len()
        && ((bytes[start] == 0 && bytes[start + 1] & 0x80 == 0)
            || (bytes[start] == 0xff && bytes[start + 1] & 0x80 != 0))
    {
        start += 1;
    }
    bytes[start..].to_vec()
}

/// The integer that the atom is, if it's at most 16 bytes long. Like CLVM's operators, this reads
/// an atom with redundant leading bytes as the same number.
pub fn bytes_int(bytes: &[u8]) -> Option<i128> {
    if bytes.len() > 16 {
        return None;
    }
    let negative = bytes.first().is_some_and(|byte| byte & 0x80 != 0);
    let mut buffer = if negative { [0xff; 16] } else { [0; 16] };
    buffer[16 - bytes.len()..].copy_from_slice(bytes);
    Some(i128::from_be_bytes(buffer))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn integers_round_trip_in_their_shortest_form() {
        for (value, bytes) in [
            (0, vec![]),
            (1, vec![1]),
            (127, vec![0x7f]),
            (128, vec![0, 0x80]),
            (255, vec![0, 0xff]),
            (256, vec![1, 0]),
            (-1, vec![0xff]),
            (-128, vec![0x80]),
            (-129, vec![0xff, 0x7f]),
        ] {
            assert_eq!(int_bytes(value), bytes, "{value}");
            assert_eq!(bytes_int(&bytes), Some(value), "{value}");
        }
    }

    #[test]
    fn values_round_trip_through_an_allocator() {
        let value = Value::list([
            Value::int(51),
            Value::atom([7; 32]),
            Value::pair(Value::int(-5), Value::atom(*b"tail")),
        ]);
        let mut allocator = Allocator::new();
        let node = value.to_node(&mut allocator).unwrap();
        assert_eq!(Value::from_node(&allocator, node), Some(value));
    }

    #[test]
    fn a_value_that_is_nested_too_deep_is_not_read() {
        // ((((..) . nil) . nil) . nil), which is as deep as it's long
        let nested = |depth: usize| {
            (0..depth).fold(Value::nil(), |inner, _| Value::pair(inner, Value::nil()))
        };
        assert_eq!(Value::nil().nesting(), 0);
        assert_eq!(nested(3).nesting(), 3);
        // A list is one deeper than its deepest item, however long it is
        let list = Value::list((0..1000).map(|_| nested(2)));
        assert_eq!(list.nesting(), 3);

        let mut allocator = Allocator::new();
        let node = nested(MAX_NESTING).to_node(&mut allocator).unwrap();
        assert_eq!(
            Value::from_node(&allocator, node).map(|value| value.nesting()),
            Some(MAX_NESTING)
        );
        let node = nested(MAX_NESTING + 1).to_node(&mut allocator).unwrap();
        assert_eq!(Value::from_node(&allocator, node), None);
        let node = list.to_node(&mut allocator).unwrap();
        assert_eq!(Value::from_node(&allocator, node), Some(list));
    }

    #[test]
    fn an_atom_counts_for_every_place_that_it_is_in() {
        // A megabyte that the allocator holds once, in a list of two and of three
        let mut allocator = Allocator::new();
        let atom = allocator.new_atom(&vec![7; MAX_BYTES / 2]).unwrap();
        let two = allocator.new_pair(atom, NodePtr::NIL).unwrap();
        let two = allocator.new_pair(atom, two).unwrap();
        assert_eq!(
            Value::from_node(&allocator, two).map(|value| value.size()),
            Some(5)
        );
        let three = allocator.new_pair(atom, two).unwrap();
        assert_eq!(Value::from_node(&allocator, three), None);
    }

    #[test]
    fn a_part_is_found_and_replaced_by_its_position() {
        // ((1 . 2) 3 4), whose parts are numbered in the order that they're written in
        let value = Value::list([
            Value::pair(Value::int(1), Value::int(2)),
            Value::int(3),
            Value::int(4),
        ]);
        assert_eq!(value.size(), 9);
        assert_eq!(value.part(0), Some(&value));
        assert_eq!(
            value.part(1),
            Some(&Value::pair(Value::int(1), Value::int(2)))
        );
        assert_eq!(value.part(2), Some(&Value::int(1)));
        assert_eq!(value.part(3), Some(&Value::int(2)));
        assert_eq!(
            value.part(4),
            Some(&Value::list([Value::int(3), Value::int(4)]))
        );
        assert_eq!(value.part(5), Some(&Value::int(3)));
        assert_eq!(value.part(7), Some(&Value::int(4)));
        assert_eq!(value.part(8), Some(&Value::nil()));
        assert_eq!(value.part(9), None);

        assert_eq!(value.with_part(0, Value::int(9)), Value::int(9));
        assert_eq!(
            value.with_part(3, Value::int(9)),
            Value::list([
                Value::pair(Value::int(1), Value::int(9)),
                Value::int(3),
                Value::int(4),
            ])
        );
        assert_eq!(
            value.with_part(8, Value::int(9)),
            Value::list_with_end(
                [
                    Value::pair(Value::int(1), Value::int(2)),
                    Value::int(3),
                    Value::int(4),
                ],
                Value::int(9)
            )
        );
        assert_eq!(value.with_part(9, Value::int(9)), value);
        // Every part, in order, is every part
        for position in 0..value.size() {
            let part = value.part(position).unwrap().clone();
            assert_eq!(value.with_part(position, part), value, "{position}");
        }
    }

    #[test]
    fn a_part_at_the_end_of_a_long_list_needs_no_more_stack() {
        // As long a list as an output or an example can be
        let list = Value::list((0..MAX_NODES / 2).map(|_| Value::nil()));
        let last = list.size() - 1;
        assert_eq!(list.part(last), Some(&Value::nil()));
        let changed = list.with_part(last, Value::int(1));
        assert_eq!(changed.part(last), Some(&Value::int(1)));
        assert_eq!(changed.size(), list.size());
        // Neither does taking it apart again, which a value that's dropped is
        drop(changed);
        drop(list);
    }

    #[test]
    fn what_was_read_is_measured_also_of_a_value_that_is_too_large() {
        let mut allocator = Allocator::new();
        // (7 "abc"): two pairs and three atoms, of four bytes together
        let value = Value::list([Value::int(7), Value::atom(*b"abc")]);
        let node = value.to_node(&mut allocator).unwrap();
        let (read_value, read) = Value::from_node_measured(&allocator, node);
        assert_eq!(read_value.as_ref(), Some(&value));
        assert_eq!(read, Read { nodes: 5, bytes: 4 });
        assert_eq!(value.weight(), 5 * 64 + 4);

        // A list of more atoms than may be read, which is read until that shows
        let mut list = NodePtr::NIL;
        for _ in 0..=MAX_NODES / 2 {
            list = allocator.new_pair(NodePtr::NIL, list).unwrap();
        }
        let (read_value, read) = Value::from_node_measured(&allocator, list);
        assert_eq!(read_value, None);
        assert_eq!(read.nodes, MAX_NODES);
    }

    #[test]
    fn a_list_reports_what_it_ends_in() {
        let value = Value::list_with_end([Value::int(1), Value::int(2)], Value::int(3));
        let (items, end) = value.items();
        assert_eq!(items, [&Value::int(1), &Value::int(2)]);
        assert_eq!(end, &Value::int(3));
    }
}
