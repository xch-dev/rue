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
//! id, its parent, its amount, and the height and the time that it was created at. An id that
//! one of them asserts has to be the id of the parent and the amount that the other asserts. A
//! puzzle that pays out by the birth height that its solution names accepts every height, each
//! for another coin, and that's neither malleable nor unsigned.
//!
//! What a spend asserts about its own coin says which coin it's of, and isn't one of the
//! conditions that two spends of a coin can differ in: for that coin, it holds either way. A
//! birth also says that the coin has an age, as a relative time lock does, and that's a
//! difference from a spend that says neither: only that one can be made by the block that
//! creates the coin. A time lock that the chain doesn't keep is no difference, because it
//! always holds or because the spend has a stricter one of the same kind.
//!
//! # What isn't modelled
//!
//! One spend of one coin is judged, whose puzzle is the program with its curried values. Whether
//! the rest of a spend bundle lets it through isn't: an announcement that's asserted, a message
//! that's received, the amounts of all the spends together.
//!
//! Neither is the time. A time lock is taken to hold, unless the locks of one spend leave no
//! time at all for a coin that's spent after it was created, with the birth that the spend
//! asserts. So two solutions that are accepted at different times, one before a deadline and
//! one after it, are two solutions for the same coin, and `malleable` reports them. What two
//! spends say about the time isn't compared either: one that asserts a birth and one that has
//! to come before that birth are taken to be of the same coin. And locks that leave no time
//! can go unnoticed where one of them, or the birth, is in the upper half of its clock (from
//! 2^31 blocks or 2^63 seconds), where a birth and a relative lock add up to more than the
//! clock has.
//!
//! The signatures aren't verified, only compared, and a key is the attacker's only if it's one
//! that the search made up. A key that the puzzle computes from the solution (the sum of two
//! keys, a synthetic key) is taken to be someone else's, even where whoever provides the
//! solution could sign for it: `unsigned` can report such a puzzle, and `overspend` can miss it.
//! A key that the puzzle takes from the solution as it is, is one of the attacker's own in
//! every solution that the search makes up. A puzzle that signs with such a key and with no
//! other needs no signature that the attacker can't make, so `unsigned` isn't applicable to
//! it, unless an example signs with another key: a key of an example is the owner's.
//!
//! A coin id that's asserted and can't be recomputed is taken to be the coin's. It's
//! recomputed from the parent and the amount if both are asserted, by the same spend or by the
//! one that it's compared with. Otherwise its parts are looked for among the first 24 hashes
//! and the first 24 amounts of the arguments and the output, so with more of them an id may go
//! unrecognised.
//!
//! Three rules of the chain aren't followed in full by [`judge`], each of which refuses outputs
//! that are accepted here: the cost of a spend is only counted as far as its signatures, its
//! new coins and its `Softfork` conditions go, the message of an `AggSigUnsafe` isn't compared
//! with the network's signing domains, and the announcements and messages of a spend aren't
//! counted.
//!
//! # How long a search takes, and how much it keeps
//!
//! A search stops after [`Config::runs`] solutions, or once its runs together cost
//! [`Config::max_total_cost`]. That cost is what the runs cost, and what reading their outputs
//! costs ([`READ_NODE_COST`] for every atom and pair), so a puzzle whose outputs are cheap to
//! build and large doesn't hold up the search. A run that fails is charged what it had cost
//! when the operator that failed began, and for a signature or a pairing that doesn't verify
//! also what that operator costs at least. What another operator did before it failed isn't
//! charged: that's one operator for each run that fails, which does no more than
//! [`Config::max_cost`] pays for. An output of more than 200,000 atoms and pairs, 2 MB of
//! atoms or 512 levels is a spend that fails.
//!
//! The search keeps spends to compare later ones with, and solutions to change again: 256 MB
//! of them at most, by a rough count of 64 bytes for every atom and pair. A spend that there's
//! no room for is compared with the ones that are kept, and isn't kept itself, so a search
//! with very large outputs or examples compares fewer spends with each other, and its report
//! says so ([`Report::out_of_room`]). A solution or an example can be as long a list as fits
//! those limits.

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
pub use value::{Read, Value, bytes_int, int_bytes};
