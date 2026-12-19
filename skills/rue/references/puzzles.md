# Puzzle and standard-library patterns

The patterns behind `examples/puzzles/` and `crates/rue-compiler/src/std/` (in the rue repo),
each with the failure it prevents. Size note: search this file by heading instead of reading it
whole; the source files it points at are longer. None of these examples are audited — review
before securing real coins.

## Singleton (`crates/rue-compiler/src/std/singleton.rue`, `examples/puzzles/singleton.rue`)

A launcher coin spent exactly once, and a top layer every later spend goes through.
`SingletonStruct` carries the top layer's `mod_hash` and the launcher's ID and puzzle hash;
spends after the first carry a `LineageProof`, the first an `EveProof`.

*Prevents:* the top layer being swapped for an impostor (the launcher ID and lineage are checked
against the coin's actual parent), and double-minting of the singleton — the top layer requires
the new coin's amount to be odd and melts the difference (`amount - 1`), so exactly one
successor of odd amount exists.

## CAT (`examples/puzzles/cat.rue`, `tests/chia_puzzles/cat_puzzles/`)

A token whose puzzle hash commits to a tail (token program) hash. The CAT layer checks the
tail hash when the tail is revealed (`RunTail`), and otherwise requires the parent to be a CAT
with `extra_delta` zero; it re-creates the coin with the same tail. Supply is kept constant by
the ring of coin announcements (`AssertCoinAnnouncement`/`AssertMyCoinId`-style checks).

*Prevents:* minting or transforming tokens outside the tail's rules — changing the tail changes
the puzzle hash, so the coin can't be re-created, and the announcement ring stops supply from
changing silently.

## Offers (`crates/rue-compiler/src/std/offer.rue`, `tests/chia_puzzles/settlement_payments.rue`)

An offer file is a signed bundle of spends. The settlement puzzle (`settlement_payments.rue`)
reads `NotarizedPayment`s — a nonce tying the payments to the offer, plus the payment list —
checks each amount is positive, creates the coins, and announces each notarized payment's tree
hash. The *offered* coin asserts that announcement with `AssertPuzzleAnnouncement`.

*Prevents:* paying wrong amounts or to wrong puzzle hashes — the offered coin only accepts the
announced payments, which are committed to the offer's hash.

## Curried tree hashes (`crates/rue-compiler/src/std/curry_tree_hash.rue`, `tree_hash.rue`)

`tree_hash` is CLVM's `sha256tree`: an atom hashes as `sha256(1 as Bytes + atom)`, a pair as
`sha256(2 as Bytes + first_hash + rest_hash)`. `curry_tree_hash` computes the hash of a curried
puzzle from the tree **hashes** of the curried parameters (not their values): each `q` layer is
`tree_hash_pair(tree_hash_atom(1), param_hash)`. Curried values are the leading parameters of
`main`.

*Prevents:* computing a curried puzzle's hash wrong — that makes the created coin unspendable,
because its `puzzle_hash` wouldn't match the real curried puzzle.

## Conditions (`crates/rue-compiler/src/std/conditions/`)

`CreateCoin`, `AggSigMe`, `AssertMyCoinId`, `AssertPuzzleAnnouncement`, … are the output
conditions of a spend, exported by name from the prelude (no import needed). Build them as
values and return the list.

*Prevents:* spends that don't do what the puzzle promised — assertions about coin IDs, amounts,
announcements and signatures (`AggSigMe { public_key, message }` signs `tree_hash(conditions)`)
are checked by the blockchain against the spend.

## Delegated conditions / spends (`examples/puzzles/p2_delegated_conditions.rue`)

A p2 puzzle that runs a delegated puzzle or condition list from the solution instead of
hard-coding an inner puzzle.

*Prevents:* whoever relays the spend from swapping the output conditions — only if the puzzle
emits `AggSigMe` over the conditions (solutions are not signed by themselves). Without it, anyone
can replace the conditions and take the coin.

## Merkle proofs (`crates/rue-compiler/src/std/merkle.rue`)

A `MerkleProof` is the sibling hashes from a leaf to the root, with one bit per level saying
which side each sibling is on; verify by hashing up and comparing to the root.

*Prevents:* accepting a leaf that isn't in the committed tree.
