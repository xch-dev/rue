use std::ops::{Index, IndexMut};

use id_arena::{ArenaBehavior, DefaultArenaBehavior, Id};

type Behavior<T> = DefaultArenaBehavior<T>;

/// An arena like [`id_arena::Arena`], with the same ids, which can also go back to an earlier
/// length (see [`Self::truncate`]).
///
/// It also differs in how it grows. A `Vec` that's full is reallocated, and on macOS, a large
/// allocation that has been reallocated isn't used again once it's freed, but stays part of the
/// process's memory. Compiling a file makes tens of megabytes of types, so the language server,
/// which compiles again after each edit, would soon use gigabytes. The items are moved to a new
/// allocation instead, which is used again. This is what the arenas that are kept with a compile
/// use, rather than the ones that only last while code is generated.
#[derive(Debug, Clone)]
pub struct Arena<T> {
    arena_id: u32,
    items: Vec<T>,
}

impl<T> Default for Arena<T> {
    fn default() -> Self {
        Self {
            arena_id: Behavior::<T>::new_arena_id(),
            items: Vec::new(),
        }
    }
}

impl<T> Arena<T> {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn alloc(&mut self, item: T) -> Id<T> {
        // `push` would reallocate the items
        if self.items.len() == self.items.capacity() {
            let mut items = Vec::with_capacity((self.items.len() * 2).max(MIN_CAPACITY));
            items.append(&mut self.items);
            self.items = items;
        }

        let id = self.next_id();
        self.items.push(item);
        id
    }

    /// The id that the next item will have.
    pub fn next_id(&self) -> Id<T> {
        self.id(self.items.len())
    }

    /// Removes the items past the first `len`. Their ids can't be used anymore, since the next
    /// items will have the same ones.
    pub fn truncate(&mut self, len: usize) {
        self.items.truncate(len);
    }

    pub fn get_mut(&mut self, id: Id<T>) -> Option<&mut T> {
        if self.arena_id == Behavior::arena_id(id) {
            self.items.get_mut(id.index())
        } else {
            None
        }
    }

    pub fn len(&self) -> usize {
        self.items.len()
    }

    pub fn is_empty(&self) -> bool {
        self.items.is_empty()
    }

    pub fn iter(&self) -> impl ExactSizeIterator<Item = (Id<T>, &T)> {
        self.items
            .iter()
            .enumerate()
            .map(|(index, item)| (self.id(index), item))
    }

    fn id(&self, index: usize) -> Id<T> {
        Behavior::new_id(self.arena_id, index)
    }
}

impl<T> Index<Id<T>> for Arena<T> {
    type Output = T;

    fn index(&self, id: Id<T>) -> &T {
        assert_eq!(self.arena_id, Behavior::arena_id(id));
        &self.items[id.index()]
    }
}

impl<T> IndexMut<Id<T>> for Arena<T> {
    fn index_mut(&mut self, id: Id<T>) -> &mut T {
        assert_eq!(self.arena_id, Behavior::arena_id(id));
        &mut self.items[id.index()]
    }
}

/// How many items the first allocation of an arena has room for.
const MIN_CAPACITY: usize = 64;

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_ids_stay_valid_as_it_grows() {
        let mut arena = Arena::new();
        let ids = (0..1000)
            .map(|item| {
                let next = arena.next_id();
                let id = arena.alloc(item);
                assert_eq!(id, next);
                id
            })
            .collect::<Vec<_>>();

        assert_eq!(arena.len(), 1000);

        for (item, &id) in ids.iter().enumerate() {
            assert_eq!(id.index(), item);
            assert_eq!(arena[id], item);
        }

        assert!(arena.iter().eq(ids.iter().map(|&id| (id, &arena[id]))));
    }

    #[test]
    fn test_growing_moves_the_items() {
        // The old allocation is still there while the items are moved to the new one, so they
        // can't be at the same address, as they often are when a large allocation is reallocated
        let mut arena = Arena::new();
        let mut moved = 0;

        for item in 0..1_000_000_u64 {
            let before = (arena.items.capacity(), arena.items.as_ptr());
            arena.alloc(item);
            let after = (arena.items.capacity(), arena.items.as_ptr());

            if before.0 != after.0 {
                assert_ne!(before.1, after.1);
                moved += 1;
            }
        }

        assert!(moved > 10, "{moved}");
    }

    #[test]
    fn test_truncate() {
        let mut arena = Arena::new();
        let first = arena.alloc("a");
        let second = arena.alloc("b");

        arena.truncate(1);
        assert_eq!(arena.len(), 1);
        assert_eq!(arena[first], "a");
        assert_eq!(arena.get_mut(second), None);

        // The next item takes the id
        assert_eq!(arena.alloc("c"), second);
        assert_eq!(arena[second], "c");
    }

    #[test]
    fn test_ids_of_other_arenas() {
        let mut arena = Arena::new();
        let id = arena.alloc(1);

        // A copy has the same ids, so what refers to the original's items can be used with it
        let mut copy = arena.clone();
        copy[id] = 2;
        assert_eq!((arena[id], copy[id]), (1, 2));

        let mut other = Arena::new();
        other.alloc(3);
        assert_eq!(other.get_mut(id), None);
    }
}
