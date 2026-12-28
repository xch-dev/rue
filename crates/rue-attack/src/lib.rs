//! Searches for solutions that make a puzzle break a property (`rue attack`).
//!
//! The search runs the compiled program with `clvmr`, as the chain does, on solutions that it
//! makes: ones that match the parameter types, and ones that don't. An output that the chain
//! would accept as the conditions of a spend ([`judge`]) is checked against the properties. A
//! property that's reported as broken comes with the solution that breaks it, so there's nothing
//! to take on trust: running the program with that solution shows the same output. A property
//! that isn't reported is one that the search didn't break, not one that holds.
//!
//! # Who the attacker is
//!
//! Whoever provides the solution, as for the lints (`malleable_condition` and the others): the
//! values of the parameters that aren't marked `#[curried]`. The attacker has keys of its own,
//! which the search makes up ([`Pool::attacker_keys`]), and no other key. So a signature by one
//! of those keys is no obstacle, and every other `AggSig*` condition is one that the attacker
//! can't satisfy alone, whatever key it names.
//!
//! # The properties that are built in
//!
//! - [`Builtin::Malleable`]: two solutions are accepted for the same coin, need the same
//!   signatures that the attacker can't make, and output different conditions. Whoever relays a
//!   spend can replace one solution with the other.
//! - [`Builtin::Overspend`]: a spend that the attacker can make alone asserts what the coin
//!   holds and creates coins that hold more.
//! - [`Builtin::Unsigned`]: a spend that the attacker can make alone is accepted, of a puzzle
//!   that needs a signature for other spends.
//!
//! # What isn't modelled
//!
//! One spend of one coin is judged, whose puzzle is the program with its curried values. Whether
//! the rest of a spend bundle lets it through isn't: an announcement that's asserted, a message,
//! a time lock, the amounts of all the spends together. The signatures aren't verified either,
//! only compared. A coin id that's asserted and can't be recomputed from the arguments is taken
//! to be the coin's.

mod engine;
mod generate;
mod rng;
mod run;
mod shape;
mod spend;
mod value;

pub use engine::*;
pub use generate::*;
pub use rng::*;
pub use run::*;
pub use shape::*;
pub use spend::*;
pub use value::{Value, bytes_int, int_bytes};
