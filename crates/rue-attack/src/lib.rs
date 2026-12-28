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
//! - [`Builtin::Unsigned`]: a spend that the attacker can make alone is accepted, and another
//!   spend needs a signature and can be of the same coin. Both are reported.
//!
//! Two spends can be of the same coin if what they assert about it agrees ([`CoinFacts`]): its
//! id, its parent, its amount, and the height and the time that it was created at. A puzzle
//! that pays out by the birth height that its solution names accepts every height, each for
//! another coin, and that's neither malleable nor unsigned.
//!
//! # What isn't modelled
//!
//! One spend of one coin is judged, whose puzzle is the program with its curried values. Whether
//! the rest of a spend bundle lets it through isn't: an announcement that's asserted, a message
//! that's received, the amounts of all the spends together.
//!
//! Neither is the time. A time lock is taken to hold, unless the locks of one spend leave no
//! time at all. So two solutions that are accepted at different times, one before a deadline
//! and one after it, are two solutions for the same coin, and `malleable` reports them.
//!
//! The signatures aren't verified, only compared, and a key is the attacker's only if it's one
//! that the search made up. A key that the puzzle computes from the solution (the sum of two
//! keys, a synthetic key) is taken to be someone else's, even where whoever provides the
//! solution could sign for it: `unsigned` can report such a puzzle, and `overspend` can miss it.
//!
//! A coin id that's asserted and can't be recomputed from the arguments is taken to be the
//! coin's. Its parts are looked for among the first 24 hashes and the first 24 amounts of the
//! arguments and the output, so with more of them an id may go unrecognised.
//!
//! Three rules of the chain aren't followed in full by [`judge`], each of which refuses outputs
//! that are accepted here: the cost of a spend is only counted as far as its signatures, its
//! new coins and its `Softfork` conditions go, the message of an `AggSigUnsafe` isn't compared
//! with the network's signing domains, and the announcements and messages of a spend aren't
//! counted.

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
