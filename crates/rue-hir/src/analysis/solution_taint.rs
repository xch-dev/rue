//! Finds the output conditions that whoever provides the solution can change.
//!
//! A puzzle's solution is provided by whoever spends the coin, but a spend is often relayed:
//! the spender hands the spend bundle to a relayer, who can change parts of the solution before
//! it is included, if nothing binds those parts — and can add spends of their own to the
//! bundle. A relayer can always censor (drop) a spend, so the interesting harm is a spend that
//! SUCCEEDS with attacker-chosen effects. A value that comes from the solution and flows into
//! an output condition is **bound** when changing it would fail the spend, and **malleable**
//! otherwise — the classic case is an unsigned `CreateCoin` amount, which a relayer can redirect
//! to a coin they control.
//!
//! What binds a value, precisely:
//!
//! - **A signature covers it**, but only when the key is trusted: the value itself, or a
//!   structural projection or hash of it (`tree_hash`), feeds the `message` of an `AggSig*`
//!   condition whose `public_key` field carries no solution data. A solution-chosen key signs
//!   nothing — the relayer substitutes their own key, changes the message, and re-signs — and
//!   `AggSigUnsafe` commits to no coin data, so its signatures replay across coins and bind
//!   nothing either. The derivation must be structural: signing `a + b`, `x.length` or
//!   `sha256(a + b)` doesn't bind `a` or `b`, since the inputs can change while the signed
//!   value stays the same.
//! - **An assertion pins it to the coin**: the value, structurally derived, feeds a field of an
//!   `AssertMy*` condition, which forces it to equal the coin's actual property. The same
//!   structural requirement applies: `AssertMyAmount { amount: a + b }` pins the sum, not `a`
//!   or `b`.
//!
//! Conditions are recognized by their **opcode** — the variant's discriminant, which is what the
//! chain sees — not by their name, so a user enum can't spoof a signature or an assertion by
//! naming a variant `AggSigMe` or `AssertMyAmount`. Bound data is bound everywhere it appears,
//! matched by path: a use at `payouts.first.puzzle_hash` is bound when `payouts` or
//! `payouts.first` is bound, since changing the part would change the bound whole — but not when
//! only a sibling such as `payouts.first.share` is bound. Binding must also hold on **every**
//! path: a signature inside one branch of an `if` doesn't bind a use in the other, so bindings
//! are intersected across sibling branches (a must-analysis) while uses are reported if any path
//! leaves them unbound. Branches of statement-level `if`s and the code after them are regions of
//! their own, since a path can leave a block early through a `return`.
//!
//! The analysis tracks solution data from the unmarked (`#[curried]`-less) parameters of an
//! entrypoint through expressions, bindings, casts, field accesses, calls to functions whose
//! bodies are visible (with each call's arguments mapped to the callee's parameters, and
//! conditions passed to a helper as an argument walked in the caller's context) and the standard
//! library, into the fields of the conditions the entrypoint returns. A condition is recognized
//! as a variant of the enum that the entrypoint's return type lists (usually `List<Condition>`
//! from the standard library, or a field of a returned struct that lists one), by the variant's
//! declared type, which is stable where the types arena isn't.
//!
//! Values the analysis can't see into are **unknown**, not clean: the result of a call to a
//! function-typed parameter, and of a recursive call cut where the function is already being
//! walked. Unknown flows are reported as uses where they reach a condition field, never treated
//! as binding, and make a key untrusted — an opaque call's result might carry solution data, so
//! treating it as clean would silence real findings.
//!
//! Fields of the cross-spend communication conditions — `AssertCoinAnnouncement`,
//! `AssertPuzzleAnnouncement`, `AssertConcurrentSpend`, `AssertConcurrentPuzzle` and
//! `ReceiveMessage` — are neither reported nor treated as binding by the malleable findings:
//! whether they pin a value depends on other spends in the bundle, which a single-puzzle
//! analysis can't see. The first argument of opcodes 61, 63, 64 and 65 is examined by the
//! `unbound_announcement` lint instead (see "Assertions about other spends" below);
//! `ReceiveMessage` remains a known false negative, not a claim that its fields are harmless.
//! Time and height assertions (`AssertSecondsRelative` and friends) ARE reported: a
//! solution-chosen delay weakens the guard outright.
//!
//! ## Conditions passed through
//!
//! Besides the malleable findings, the walk records values that hold conditions the puzzle did
//! not build and reach the output as they are — as the returned list, as the tail of a list
//! (`[a, ...source]`), as a spread before other items (`[...source, a]`), or as a single item —
//! and classifies them after the walk into `PassthroughCondition` findings for the
//! `passthrough_conditions` lint. Bindings, blocks, `if` branches, casts, struct and tuple round
//! trips, and visible helpers that return their parameter are all followed. So is the right operand
//! of `&&` and `||`, which is the expression's value as it is where the left operand doesn't
//! decide: a list of conditions that's cast to `Bool` comes out of `open && list` whole, so the
//! operand is walked like a branch of an `if`. There are two families with different rules:
//!
//! - **Attacker-chosen** (`PassthroughSource::Solution`, an unmarked parameter or a part of one,
//!   and `SolutionPuzzle`, the result of calling a function that is solution data): reported
//!   unless bound, by the same rule as the malleable findings — checking the conditions does not
//!   change who chooses them, so only a signature or a pin silences the lint.
//! - **Trusted** (`InnerPuzzle`, the result of calling a `#[curried]` function-typed parameter;
//!   `External`, an `extern fn` loaded from a file; `Computed`, a callee the analysis can't
//!   resolve that carries no solution data): reported unless the puzzle *looks at* the result —
//!   some binding or helper parameter that carries it to the output is referenced anywhere else
//!   (a loop over it, a type guard, a destructuring, an argument to a helper that reads it).
//!   Returning a trusted inner puzzle's conditions untouched is wrong only when the outer puzzle
//!   has rules about outputs, which no structural test can see, so the never-looked-at shape is
//!   the one reported.
//!
//! A value is recorded only in output structure (not inside a `first`/`rest` projection, not
//! inside the arguments of a cut recursive call, not inside a struct initializer that is itself
//! in list-item position), in a position that is a list item, holds a list, or is unknown, and
//! when its type can hold conditions — a variant of the element type somewhere in it, or a type
//! that doesn't say what's in it (`Any`, a generic); a named struct that isn't a variant is data
//! unless a cast turns it into a condition (decided after the walk from `cast_conditions`).
//!
//! A projection of anything but a parameter — a field of what an `if` chooses, of what a block or
//! a helper with several returns gives, of an updated struct, or an item of a list that's built
//! around the solution's — is followed to every part of the solution, and every call of a function
//! that can't be seen into, that it may be by `reach`, which looks through those the same way the
//! walk does. So is a function that's called, when it's one of several, along with what it returns
//! if it's one of the puzzle's own; a position in a struct or tuple that's conditions in only one
//! reading of its type; a list that's cast to a single condition; and what's in each place that can
//! hold conditions when a tuple, list or struct is written where it's read as something with another
//! layout, such as `(1, (conditions, nil))` that's cast to a struct (see `Walker::note_reshaped`).
//!
//! Known limits of the pass-through classification, on top of the general ones below:
//! entrypoints whose return type lists no condition element are skipped; a call result that is
//! taken apart (`inner(..).rest`, a destructure-and-reassemble, an identity loop) is never a
//! whole pass-through, and if the function is from the solution (`puzzle(...solution).conditions`)
//! only a loop or a recursive function over the result is reported, by `malleable_condition`;
//! solution data handed to a trusted opaque callee reports only the
//! trusted-callee finding, or nothing if the result is looked at; "looks at" is syntactic — any
//! second reference counts, and it need not be on every path; a filter that lets a reserved
//! condition through is not detected; signing the result of a trusted inner puzzle is not
//! recognized as filtering, except through the look-at rule; a signature over a value that an `if`
//! chooses does not bind the values it chooses from, and neither does one that's built next to the
//! conditions in a branch or a helper if both are then read back out of it (`(if f { Out {
//! conditions: [sig, ...cs] } } else { .. }).conditions`), which `malleable_condition` reports as
//! well; what's only passed on through the arguments
//! of a recursive call is left to the malleable findings; and intended pass-through wrappers
//! with a curried inner puzzle warn until allowed. A condition in a struct whose only field is
//! spread is left to the malleable findings, and a condition that's built as a raw pair or list is
//! reported by neither, even if its opcode is from the solution (`(opcode, arguments)`). What's
//! signed inside of a tuple, list or struct that's written as another layout than it's read as warns
//! on fully signed code, as it does in `malleable_condition`, and so does the state in a struct that's
//! read back out of an `Any` by a cast. A part of a loop's or a recursive function's result
//! (`(for c in conditions { c }).rest`) is left to the malleable findings too, and so are a function
//! that's called again by a lambda that's passed to it, and the fields of a struct that's written in a
//! field or a tuple whose type is a union with it, such as an optional field (`Outer { out: Out { .. }
//! }` with `out: Out | nil`) or a recursive struct. What a trusted inner puzzle returns is reported by
//! neither there. A value that's a tuple with a list of conditions where a list would have an item is
//! never read as a list in a union (see `Walker::is_other_tuple`), but if its first element can be a
//! condition itself (`((Int, List<Condition>), nil) | nil`), nothing that it's signed with binds.
//! What's cast to a condition without having a declared type, such as a tuple or a `List<Bytes>`, is
//! recognized by its layout, so other data with the same type can be reported too. A list of what
//! has no layout, such as a `List<Int>`, is recognized by being read as conditions as a whole. A value
//! that's declared as an atom isn't conditions where it's written in a tuple, list or struct that's
//! cast (`unchecked_cast::<List<Condition>>([number])`), although nothing checks what the solution has
//! there, so that's reported by neither. A tuple that's written as a list, with a struct or a tuple in
//! it that holds the conditions (`[Out { .. }, 2]`), warns on fully signed code, and `[(1,
//! conditions)]` where the type can be a list is read as one, whose conditions are a Remark's memo.
//!
//! ## Assertions about other spends
//!
//! An announcement's id is `sha256(announcer + message)`, where the announcer is the spending
//! coin's id (`AssertCoinAnnouncement`) or puzzle hash (`AssertPuzzleAnnouncement`). Announcements
//! are shared by every spend in the block, so an assertion says exactly as much as its id does.
//! The id has two parts: the **announcer** (who made the announcement — if the solution chooses
//! it, the assertion can be pointed at a coin of the spender's own) and the **message** (what was
//! announced — if the solution chooses it, nothing ties the announcement to this coin, so the
//! same one also satisfies another spend that asserts it). `AssertConcurrentSpend` and
//! `AssertConcurrentPuzzle` assert that another coin is spent alongside this one; their single
//! argument is that coin's id or puzzle hash, judged by the same rule as the announcer.
//!
//! A part is **built from the solution alone** — and reported by the `unbound_announcement` lint —
//! when it holds free solution data (from an unmarked entrypoint parameter) and neither a value
//! pinned to this coin or covered by a trusted signature (the same must-sets `malleable_condition`
//! reads, via `bound_at`) nor a value that derives from a `#[curried]` parameter. The walk records
//! every condition field's value in `asserted`; `unbound_announcements` then splits the first
//! argument of opcodes 61 and 63 at the visible `sha256` — the first concatenation leaf is the
//! announcer, the rest the message — looking through bindings, casts, visible helpers and
//! `sha256_inline`, and judges each part from its leaves' taint and curried flags. An id that is
//! not a visible hash is judged as a whole.
//!
//! Known limits, on top of the general ones below: an id with no solution data is never reported;
//! one anchor binds the whole part; an id read back out of a struct or list field is
//! judged as a whole; the first operand is taken as the announcer without a length check (an
//! empty literal prefix counts as the announcer); a curried function vouches for its result;
//! `ReceiveMessage` and the creating side are not examined; only struct initializers of a
//! condition variant are examined; a trusted announcer vouching for a solution value is reported
//! (fail-closed); unmarked puzzles warn on nearly every assertion; in-program checks do not bind;
//! a pin that a loop or recursion reaches on another path does not bind uses in the body; a
//! helper reached with several arguments is judged per call; curried values captured by a fold's
//! state are not carried. Fail-closed, accepted: a constant in a `coinid` puzzle-hash slot is
//! reported where a `#[curried]` value is not; an id that's itself the message of a trusted
//! signature is reported; a recursion that swaps the announcer is caught only by
//! `malleable_condition`.
//!
//! Path-separated alternatives are tracked through `if` expressions, block exits, visible
//! function calls, list literals (built from the end like cons cells, with `first`/`rest`
//! fields recorded), struct and pair construction, and binary operators, so a bound value on
//! one path doesn't silence an unbound one on another. Alternatives are combined as a cross
//! product at construction sites and joined (fields included) at `if` joins and block exits,
//! capped with deduplication and a fail-closed fallback to one alternative per taint entry.
//! Unresolved reads split the taint into one alternative per entry, so a pinned sibling
//! doesn't hide an unbound value. They are not tracked through: recursion (only the first
//! iteration is checked); ids read back out of a struct or list field (judged as a whole);
//! loops over non-literal lists; a preimage whose first piece is conditional but whose whole
//! is not (only the whole-preimage case splits per path); long `else if` chains past the
//! preimage depth (judged as a whole); and a loop's whole tail read as a value (the tail's
//! fields are joined but not its alternatives). Each of these can silence a finding that the
//! merged-taint rule would report.
//!
//! ## Coins that are recreated
//!
//! A puzzle only learns what its coin holds from the solution, and the chain checks that claim
//! only when an `AssertMy*` condition asserts it. A puzzle that continues its coin outputs a
//! `CreateCoin` for the next one, with an amount that it computes from what it was told; if that
//! isn't asserted, the new coin's amount isn't tied to the amount that this coin holds.
//!
//! Every value is judged path by path here: what one branch of an `if`, or one `return` of a
//! helper, gives a value says nothing about the others, so each alternative of a value carries
//! what the value is on that path by itself (`Alternative`, `Asserted::paths`).
//!
//! A `CreateCoin` (opcode 51) **recreates the coin** when what's in the slot of its first
//! argument, the puzzle hash, is one of these on some path:
//!
//! - **pinned**: exactly a solution value (an unmarked parameter or a part of one) that an
//!   `AssertMyPuzzleHash` asserts as it is, or that the puzzle hash of the `coinid` that an
//!   `AssertMyCoinId` asserts is built from. The assertion only has to be one that can be output
//!   along with the `CreateCoin`, which is any that isn't in another branch of the same `if`: on
//!   the path that outputs both, the coin is recreated. In the body of a loop, or of a function
//!   that calls itself, the other branch counts too, since one iteration can take one branch
//!   and another the other (`Region::recursive`). A function also calls itself through a
//!   callee that an `if` chooses or that's read out of a struct, which the output walk doesn't
//!   follow: such a call counts for every body being walked that it can run again
//!   (`Walker::mark_reentered`). A pin in what a recursive call is given counts as well, since
//!   the call may output it;
//! - **computed**: computed from a `#[curried]` parameter (`Value::computed`), by hashing it or
//!   deriving a value from it in another way, rather than being one or a part of one as it is
//!   (`Value::bare`), a struct, tuple or list that holds one, or what a curried function returns
//!   (`Value::vouched`). A puzzle can't hold its own hash, so it's given its mod hash when the
//!   coin is created and hashes the next coin's state into it; a curried puzzle hash that's used
//!   as it is, is a destination, also when it's read back out of a list of payments. What's read
//!   from a value whose parts aren't told apart, and that holds something that's computed from a
//!   curried value, may be that part (`Alternative::reads_curried`).
//!
//! An argument's slot is a field of the condition; a field that a struct update takes from the
//! value that it updates, which is read from that value by name (`Walker::tail_fields`); or the
//! part of a spread field that's laid out there, as in `Make = 51 { ...payment: Payment }`
//! (`Walker::value_at`). The chain sees the same condition in each case.
//!
//! It's reported by the `unchecked_recreate` lint when, on some path of its amount (the slot of
//! the second argument), the amount holds solution data, isn't all what a call whose callee can't
//! be seen returned (`Alternative::chosen_elsewhere`: an inner puzzle chooses the amounts of the
//! coins that a layer wraps), and on some path that outputs the condition no assertion of the
//! coin's own amount ties it. Such an assertion is an `AssertMyAmount`, or an `AssertMyCoinId`
//! whose id is a visible `coinid` on every path (`Walker::coin_parts`), in true output position
//! (as for `binding_allowed`). It asserts what its value holds on every path that the value takes:
//! `AssertMyAmount { amount: if first { a } else { b } }` asserts neither. It ties a path of the
//! new amount that holds a flow that it asserts (by path prefix, as in `bound_at`). When what it
//! asserts holds no solution data on any path, the puzzle knows what the coin holds without the
//! solution, and that ties a path of the new amount that's built from a `#[curried]` value; an
//! amount that's built from the solution alone is still a claim that nothing checks. Signatures
//! don't count, unlike for the malleable findings: there the question is whether someone who
//! relays the spend can change a value, here whoever signs is who makes the claim.
//!
//! An assertion also ties an amount that's built from the very value that it asserts, whatever
//! that value holds on each path: after `let my_amount = if first { launcher_amount } else {
//! proof.amount }`, asserting `my_amount` ties `my_amount - withdrawal`. Which value a node is,
//! is a number that two nodes share when they're the same whenever the puzzle runs
//! (`Walker::identity`): a binding wherever it's used, two calls of a function with the same
//! arguments, and a `for` loop or a lambda wherever what it captures is the same
//! (`Walker::closure_identity`). An amount is built from a value when it's that value or computed
//! from it by arithmetic, on every path that it takes, also when it's read back out of a struct
//! or a pair that's written in the same function, or taken from the struct that an update takes
//! its other fields from (`Walker::built_from`). All of this only holds for a value that the
//! puzzle is told on some path, by the solution or by what's curried: one that it computes from
//! constants alone is the same wherever it's written, named or not, so `AssertMyAmount { amount:
//! ONE }` says nothing about `claimed + ONE`.
//!
//! An assertion that's built in a fold doesn't tie anything if a later iteration can drop it
//! while keeping the coins (`Asserted::kept`, by the rule that `Walker::drop_unkept` has for what
//! binds). An iteration that drops what the one before asserted only asserts the same thing again
//! if nothing of the iteration picks what's asserted: neither the solution data in it, nor which
//! value it is, may be read from the loop's item or from its result so far. An `if` on the item
//! that picks between two values from outside of the loop reads it without any of the item's data
//! ending up in the value (`Walker::identity_reads`). A function that calls itself is judged the
//! same way, since each call can output only a part of what the call inside of it returned
//! (`Walker::exit_loop`), and what's asserted in an argument of a recursive call ties nothing.
//! That goes for the entrypoint too, and for a function that calls itself through a call that the
//! output walk doesn't follow: a callee that an `if` chooses or that's read out of a struct
//! (`Walker::mark_reentered`), or a callee from outside of the puzzle that's given a function
//! which runs the body again, such as a lambda that calls the function it's written in. What such
//! a call returns can be what the body returns, so it's a read of the body's own result. Where
//! only one field of what such a function returns is walked (`out.asserts`), a return path whose
//! other fields output something of what the call inside returned has to keep the walked field's
//! part of it too (`Walker::read_other_fields`): `Out { coins: [coin, ...r.coins], asserts }`
//! keeps every call's coins and only the outermost call's assertions. And where the function
//! reads another field of what the call inside returned than the one that's walked, or reads it
//! in a way that doesn't say which, its whole body is walked for what it uses, since a condition
//! can move from one field to the other (`Two { a: r.b, b: [coin] }`).
//!
//! A function that's written out can call itself more than once, and what each of those calls
//! returned is kept or dropped by itself: `[mine, coin, ...go(left), ...rest_of(go(right))]`
//! keeps all of one result and drops the assertion of the other. So the reads of each call's
//! result are judged apart (`Walker::read_groups`), by the call that's cut and the calls that the
//! walk went through to get to it (`Walker::sites`). The same goes for the fields of a struct
//! that's returned: each call that the other fields output something of has to be kept by the
//! field that's walked, and which calls those are is read from what's written in the other
//! fields (`Walker::calls_reaching`). A field that only computes an atom from what a call returned,
//! such as `total: r.total + amount`, outputs nothing of it, and neither does a helper function
//! that computes one from what it's given (`total: add(r.total, amount)`): what a call is given is
//! only followed for the parameters that the callee's result can hold something of
//! (`Walker::parameters_output`). And where the function calls itself for each item of a list, in a
//! fold, the fold has to keep what each of those calls returned: it's another result for every
//! item, so an iteration that drops a part of what the fold has so far doesn't build the same thing
//! again (`Walker::drop_unkept`).
//!
//! A helper that's called in such a function's body is a part of that body. If only one field of
//! what the helper returns is walked, its other fields are read in the same way for every function
//! that's written out around it: `Out { coins: [...a.coins, ...b.coins], asserts: a.asserts }`,
//! with `a` and `b` two calls of the function that the helper was called by, outputs the coins of
//! both and the assertions of one, and each of the two is a call whose assertions have to be kept
//! (`Walker::read_other_fields`). A call of one of those functions is a read of that function's
//! result there, not of the helper's, and neither is a call of something that only runs the helper
//! again through one of them. And a helper that calls itself is a fold that's written out: what it
//! reads of the results of the functions around it is a part of its own result, which the call that
//! it was made by has to keep. `[...go(first), ...rest_of(each(rest))]` drops the first condition
//! of what `go` returned for every item but the first, so that read keeps nothing
//! (`Walker::drop_unkept_reads`). What a function builds for a call of itself, such as the next
//! value of an accumulator, is that call's to output or to drop, in a run of the body that isn't
//! walked. A read there keeps nothing either, unless the argument is the parameter itself, passed
//! on as it is, which holds the same value in the next run (`Walker::in_built_args`).
//!
//! A call that isn't followed returns what its callee makes of the body's result, which doesn't
//! have to be all of it: the callee can be another function, which runs the body again and
//! returns its result without the first condition. Such a read is of no part of the result
//! that's known, wherever it's output, and of no field that's known, unless every function that
//! the callee can be, or that the call is given, returns the result as it is on each of its
//! paths (`Walker::call_forwards`): the function itself, or one whose value is a call of it by its
//! name, also through other functions, bindings and `if`s. A call of the callee itself adds nothing
//! to that where it's returned as it is. Anywhere else it's what the callee returns, which is the
//! very thing that's judged: `rest_of(skip(rest))` on one path, next to `go(rest)` on another, is a
//! part (`Walker::is_apart`). A callee that spreads the result into a list returns all of it,
//! somewhere later in the list, which is only known to be kept where the call is output whole:
//! `[note, ...go(rest)]`, or `[...go(first), ...each(rest)]` for what several calls returned
//! (`Forwards::Moved`). A callee from outside of the puzzle is trusted to return what a function
//! that it's given returned. It can call such a function with anything, though, so a parameter of
//! one that can hold conditions may hold the result, and `fn(r) => r.rest` returns a part of it.
//!
//! Two fields of what one call returned that are read in the same place (`[...out.asserts,
//! ...out.coins]`) are walked in the same regions, one for each of the callee's return paths
//! (`Walker::field_regions`): the call returns by one path, so what one field holds there is
//! output along with what the other field holds on that path, and with nothing that either holds
//! on another. A coin on one path is tied by the assertion that's returned with it, not by one
//! that another path returns, and a pin on another path isn't output along with it, unless the
//! call is made again (`Region::recursive`). The other lints' bindings are matched the same way.
//!
//! An assertion of a part of a value whose parts aren't told apart, such as what's read from a
//! struct after it's cast to another layout, asserts none of the solution data that it holds,
//! which names the whole value there (`Value::inexact`). Neither does one of what a recursive
//! call returns where it's cut: the call is given all of its arguments' solution data, but the
//! calls inside of it can return any one of them, so `AssertMyAmount { amount: largest(more,
//! claim) }` asserts neither `claim` nor anything in `more`. Such an assertion only ties what's
//! built from that very value. Which solution data isn't known to be held is kept for each entry
//! (`Alternative::inexact`), so what's computed from such a value and from another one still
//! asserts the other one's: `change + total(payments)` asserts `change`.
//!
//! A pin counts wherever it may be output, not only in true output position: in a fold or a
//! recursion that may drop it, in what a recursive call is given, and where the walk only looks
//! at what's used, such as a struct that a field is read from without the walk knowing which, or
//! an argument of a call that it can't see into. Only what's data, inside of another condition or
//! of an item that isn't one, doesn't. A struct that isn't a condition is no such item where it's
//! in what a call is given whose body isn't walked for it, a callee that can't be seen into or a
//! recursive call that's cut, even if the call itself is an item: the callee can read a
//! condition out of the struct and output it (`Asserted::given`). What's in it is examined
//! whichever field the callee reads, here and for the assertions about other spends.
//!
//! For the value of a call, the callee is also seen into when it's one of several functions of
//! the puzzle's own: chosen by an `if` or an early `return`, returned by another function, or
//! read out of a struct, a tuple or a list that's written in the puzzle, through fields, `first`
//! and `rest` and the struct that an update takes its other fields from
//! (`Walker::visible_callees`). On a path where the callee is something else, such as a curried
//! function, the call is one that can't be seen into, on that path only. The output walk
//! doesn't follow such a call, and still reports it as one that it can't see into.
//!
//! Known limits, on top of the general ones below. Silent where there may be harm: one flow in
//! common ties a path, so an amount that's built from the asserted one and from an unrelated claim
//! isn't judged further, and neither is one that's built from a part of what's asserted
//! (`AssertMyAmount { amount: a + b }` ties `a - w`), nor one that a recursion picks out of the
//! asserted amount and other claims (`amount: largest(more, my_amount)`); likewise, an asserted amount that the puzzle
//! knows ties whatever is built from any curried value, not only from that one; an amount with no
//! solution data is never reported, though the coin may hold more than the puzzle gives the next
//! one; an amount that's all what a call that can't be seen into returned isn't judged, even when
//! the puzzle has rules about it, and that includes a function from the solution, one of the
//! puzzle's own that's an item of the list that a loop goes through, that's read by another layout
//! than it's written in, that's reached through more than 32 bindings, fields, calls and branches
//! (an `if` that chooses takes three of them, so ten `if`s that each choose between two uses of
//! the one before are too many), or that's one of more than eight; a puzzle hash is only
//! recognized as the coin's own when it's pinned or
//! computed from a `#[curried]` value, so a puzzle without markers is only recognized by a pin, and
//! one whose curried values are captured by a fold's state isn't (`captured_by_loop` carries taint
//! only); a pinned puzzle hash has to be the asserted value itself, so `AssertMyPuzzleHash {
//! puzzle_hash: wrap(inner) }` pins nothing that's recognized, and neither does a value that's
//! cast to `Any` and narrowed back (`let ph = my_ph as Any; assert ph is Bytes32;`); whether a
//! call that the output walk doesn't follow can run a body again is read from the functions that
//! the program refers to there, and from what the parameters of the calls being walked hold, so
//! one that's only reached through a parameter of a function that isn't being walked isn't seen
//! to; a curried function's result is a
//! destination, even if it wraps the coin's own puzzle; only struct initializers of a condition
//! variant are examined, so a `CreateCoin` that's built by a cast or as a raw pair, passed through
//! from the solution or returned by an inner puzzle isn't, and neither is one that's built inside
//! of a function that the puzzle gives to a callee from outside of it, or inside of one of several
//! functions that a callee is chosen from (`passthrough_conditions` reports those calls); a callee
//! from outside of the puzzle is trusted to return what a function that it's given returned, as
//! it is; an argument inside of a spread field is
//! only found where the types say how the field is laid out; entrypoints whose return type lists no
//! condition element are skipped; a recursive function's deeper iterations aren't examined, so an
//! amount that's tied in the first call and built from another argument in the ones inside of it
//! (`go(xs.rest, xs.first)`) isn't reported, and neither is a coin that only the calls inside of
//! the first one leave without its assertion, because they're given another function than the
//! first call is: a function parameter is taken to be the function that the first call names, in
//! every call, since the recursive call is cut before what it passes on is looked at. So
//! `...f(go(xs.rest, v, rest_of))`, first called with a function that returns what it's given, is
//! read as keeping all of what every call returned, though each call after the first drops a
//! condition of it, and `...f(xs.first)`, first called with a function that asserts the amount, as
//! asserting it in every call, though the calls inside are given one that doesn't
//! (`go(xs.rest, v, note)`); two function parameters that the recursive call swaps, and a function
//! that a helper builds for its own next call (`pass(n - 1, below, fn() => rest_of(below))`), are
//! read the same way; an asserted amount that's the right operand of `&&` or `||` counts as
//! asserted on every path, though it's only the value where the left operand doesn't decide:
//! `AssertMyAmount { amount: unchecked_cast::<Int>(ok && unchecked_cast::<Bool>(claim)) }` asserts
//! `()` when `ok` is false, and still ties `claim`, since the value of such an expression is one
//! path that holds what both operands do, not a path for each outcome as in the output walk (the
//! same thing written as `if ok { claim } else { 0 }` asserts nothing; it takes two unchecked
//! casts to write it with `&&`, and the malleable findings still report `claim` there, which such
//! an assertion doesn't pin for them); whether
//! the coin itself is one that the puzzle made (its lineage), and whether the state in a computed
//! puzzle hash matches the new amount, aren't checked.
//!
//! Extra warnings on safe code: the paths of the puzzle hash and of the amount aren't matched up,
//! so `if close { (destination, rest) } else { (own, my_amount) }` is reported when `rest` isn't
//! tied, though it never goes to the coin's own puzzle; a pin in the other branch of an `if` counts
//! inside of a loop or a recursive function even when the `if` goes the same way for every item
//! (`for a in amounts { if close { pin } else { coin } }`); a new amount that's only compared with
//! the asserted one (`assert new_amount > my_amount`) is reported, since checks inside of the
//! program aren't seen; the fields of a struct that a `fold` or a recursion carries aren't told
//! apart once it's cut, so `state.left` is one of everything in the state, and it's reported even
//! if `left` starts from the asserted amount (an `Int` state, or subtracting the state's sum
//! afterwards, is silent); for the same reason a field that's read from a struct that's a solution
//! value on one path names the whole value there; an asserted amount that's a constant on one of
//! its paths, such as the base case of a recursive sum in `AssertMyAmount { amount: total(payments)
//! }`, asserts nothing but that very value (so it ties `total(payments) - fee`, not
//! `payments.first.amount`; asserting `change + total(payments)` ties `change` too); the same
//! expression that's written twice isn't known to be the same value (`AssertMyAmount { amount: if f
//! { a } else { b } }` next to `amount: if f { a } else { b }`), and neither is a field that's read
//! twice from a value that an `if` chooses or that's cast to another layout, so such a value has
//! to be bound once and used twice; a fold or a function that calls itself, and that outputs only
//! a part of what the iteration before built, is reported when what each iteration asserts is
//! read from one of its own parameters, even one that's passed on unchanged (`go(xs.rest,
//! my_amount)`) or an item that doesn't change the value; a pin in an argument of a recursive
//! call counts even if the call drops it; a call that the output walk doesn't follow, whose callee
//! may be something that the analysis can't find, makes a pin in the other branch of any `if`
//! count; a condition in a field of a struct that's read by a field access that isn't resolved
//! (through two calls, from a loop's item, from what an `if` chooses, or in a helper that's given
//! the struct by anything but a struct literal) is examined whichever field is read, so a
//! `CreateCoin` in a field that isn't output is reported, and an assertion of the amount there
//! doesn't count, while a pin there does even if it's in a field that isn't output; an asserted
//! amount that a function computes by passing it on to itself (`add(change, payments)`, with the
//! sum so far as an argument) asserts nothing but that very value, like anything that a recursive
//! call returns, so it has to be bound once and the new amount built from it, and the same goes
//! for a function that's called again while it's being evaluated by a lambda that it's given; a
//! call that the output walk doesn't follow, whose callee may be a function of the puzzle's own
//! that isn't found (one that's cast to a named function type, one of more than eight, one
//! that's only reached by more than 32 steps), is taken to return what any function that's being
//! walked returns, the entrypoint's included, so unless its result is output whole, what those
//! assert that's read from one of their own parameters ties nothing; the same holds for what a
//! callee from outside of the puzzle returns when it's given a function that runs a body that's
//! being walked, and a pin in the other branch of an `if` in that body counts; a function that
//! calls itself and returns a struct has to keep each field's part of what the call inside
//! returned on every path where it outputs any of it, and what it puts in a field that isn't
//! output is examined when it reads another field of that result than the one that is; a field
//! of what the call inside returned that's read through another function (`wrap(rest).asserts`,
//! `same(go(rest)).asserts`) isn't known to be kept, and a field that passes on a value of that
//! result as it is counts as outputting it, even one that's typed as a number (`count:
//! below.count`), since a cast can hide anything in it, and so does one that a helper returns as it
//! is on some path (`larger(below.total, amount)`) or that's the right operand of `&&` or `||`
//! (`ok: amount > 0 && below.ok`, where `below.ok && amount > 0` computes a new value); what a
//! function builds for a call of itself isn't followed into that call, so a helper that gathers
//! what another function's calls returned in an accumulator (`each(rest, [...go(first),
//! ...so_far])`) is reported though it keeps everything, like a function whose own assertions are
//! in one, and so is a result that's passed on in another parameter than the one that it came in; a
//! callee that isn't followed and returns what it returned itself through another function
//! (`same(skip(rest))`) is taken to return a part, and one that adds something to the result is
//! only known to keep it where the call is output whole, so dropping what it added again is
//! reported; a tree that's walked by a fold over a struct of two lists is reported, since the other
//! field's read of each call is taken to be on every path through the function, also where the list
//! is empty (a fold over one list isn't), and so is the same fold written as a helper function that
//! calls itself; what a function's calls returned, gathered in a list of their own (`for kid in
//! kids { go(kid) }`) and spread out of it afterwards, by a fold or by a helper, isn't known to be
//! kept either, since an item that's read out of a list is a part of that list;
//! two fields of one call's result that are read in different branches (`[...out.asserts, ...if
//! f { out.coins } else { nil }]`) aren't matched by return path, and neither are two calls with
//! the same arguments; a read of a call's result inside of a lambda that's called in the body
//! counts as another call's than a read of the same binding outside of it, so `[...below,
//! ...rest()]`, with `rest` a lambda that returns a part of `below`, is reported though all of
//! `below` is output; a struct that's given to a call whose body isn't walked for it is examined
//! whichever of its fields the callee reads, and an assertion of the amount in it doesn't count;
//! a callee from outside of the puzzle that's given a function which runs a body again, along
//! with one that takes conditions, is taken to return a part of the body's result; a function
//! that's the value of a field next to the one that's called (`Calls { below, other }` read
//! through a helper) counts as one that the callee can be; an
//! amount that's built from the asserted value on some of its paths only is reported with what it's
//! built from on all of them; an asserted amount that's a constant ties what's built from a
//! `#[curried]` value, but not what's built from the same constant and a value from the solution
//! (`AssertMyAmount { amount: 1000 }` next to `amount: 1000 - withdrawal`), which looks the same as
//! a claim that has nothing to do with it, whether the constant is written twice, named or bound
//! once (an amount that's curried is tied); a destination that a recursive function picks out of a
//! curried
//! list (`nth(destinations, index)`) is taken for a hash that's computed from the list, since what
//! the deeper calls do with their arguments isn't seen (a `for` loop over the list is silent); an
//! inner puzzle's amount that the puzzle changes by a value from the solution is judged, and the
//! value named; a coin that's created for another puzzle whose hash is computed from a `#[curried]`
//! value is taken for a recreation, and so is a destination that's read from a value that holds
//! such a hash along with solution data, when its parts aren't told apart; a coin id that's
//! computed with `sha256` instead of `coinid`, read back out of a struct, returned by a function
//! that can't be seen into, or reached through more than 32 bindings, calls and `if`s asserts
//! nothing that's recognized; an assertion that a loop or a recursion reaches on another path
//! doesn't cover; a helper that's reached by several calls is judged for each; past 64 paths a
//! value's alternatives are split into one per entry, which no assertion of another entry ties.
//!
//! ## Coins that continue a lineage
//!
//! Every recreation that's recognized, whatever its amount is, is also given to
//! [`super::singleton_parity`], which asks another question of it: whether a layer that wraps the
//! odd output of its inner puzzle, as a singleton does, limits that to one coin in a spend, and
//! requires its own amount to be odd. Three things are recorded for it here. The values from the
//! solution that are asserted to be the coin's amount as they are, on every path that outputs the
//! recreation: the same must-sets as above, with a flow of its own for each such value, since a
//! value that the asserted amount is only built from says nothing about its parity. They're kept
//! for each walk of the recreation's struct (`RecreationWalk`), along with the assertions that
//! the walk outputs, which is how that module tells the walks apart. Each value has the place
//! where it's laid out in its parameter (`OwnAmount::position`), from the steps that the reads
//! on the way to it are compiled to (`note_position`): the names of the fields don't say that,
//! since a value that's read as another layout has the same names in other places. Whether the
//! recreation's amount comes out of a call that can't be seen into, so the coin is one that an
//! inner puzzle creates. And whether the puzzle checks where its coin comes from: an
//! `AssertMyParentId`, or the parent of the `coinid` that an `AssertMyCoinId` asserts, that's built
//! from a `#[curried]` value. Counting the coins and reading the checks is that module's own pass
//! over the entrypoint, which has its own step budget and its own limits.
//!
//! ## Signatures that don't say what the coin holds
//!
//! A spend's fee isn't written in any condition: it's the amount that the coin holds, minus the
//! amounts of the coins that the spend creates. The malleable findings are about the second of
//! those, what someone who relays the spend can change in what's output. This is about the
//! first. Whoever signs a spend agrees to its fee only if what's signed says what the coin
//! holds, and four of the eight `AggSig*` conditions don't: `AggSigPuzzle` appends the coin's
//! puzzle hash to the message, `AggSigParent` its parent, `AggSigParentPuzzle` both, and
//! `AggSigUnsafe` nothing. The same signature is as valid for another coin with that puzzle
//! hash, with that parent, or of any puzzle that asks for it, with the same solution and so
//! with the same outputs. If that coin holds more, the difference is a fee that nobody signed
//! for, which whoever relays the spend takes with a spend of their own that's added to it. The
//! other four (`AggSigMe`, which appends the coin's id, and the three that append the amount)
//! say it themselves.
//!
//! Every signature of the first four that's built by a struct initializer in output position
//! is reported by the `unsigned_fee` lint (`unsigned_fees`), whatever its key and its message
//! are and wherever it may be output, unless something that's output on every path that
//! outputs it says what the coin holds:
//!
//! - **a signature that does**, by a key that the solution doesn't choose (the rule for a
//!   trusted key above): the spend can't be moved to a coin with another amount unless that key
//!   signs again;
//! - **an assertion of an amount that the puzzle fixes**: an `AssertMyAmount`, or an
//!   `AssertMyCoinId`, of a value that holds no solution data on any path, and that reads no
//!   parameter but the entrypoint's `#[curried]` ones where it's computed, through bindings,
//!   constants and the bodies of the functions that it calls (`reachable_symbols`). That's
//!   stricter than the solution data in the value: the condition of an `if` that picks between
//!   two constants leaves none in it, and still lets the solution choose. For an id that's
//!   written as a `coinid`, it's the amount in it that's looked at (`written_amount`). A value
//!   that reads a `#[curried]` parameter is only fixed for a coin with the same curried values,
//!   which `AggSigPuzzle` and `AggSigParentPuzzle` require of the other coin and the other two
//!   don't: the same puzzle with another balance curried in asks for the same signature;
//! - **an assertion of an amount that's signed**: such an assertion of a value from the
//!   solution as it is, on every path that it takes (a parameter or a part of one, exactly),
//!   that's covered by a signature of any of the eight kinds whose key is trusted, by the same
//!   prefix rule and the same must analysis as the bindings of the malleable findings. Here
//!   `AggSigUnsafe` counts: its signer is told the amount, whichever coin it's replayed on. An
//!   amount that's computed (`a + b`) isn't looked into, even if all of it is signed;
//! - **a coin that's created with what's left**: a `CreateCoin` whose amount is built by
//!   arithmetic from the very value that an `AssertMyAmount` or the `coinid` of an
//!   `AssertMyCoinId` asserts, on every path that it takes (`Asserted::built_from`, as for the
//!   coins that are recreated), or that holds on every path the value from the solution that's
//!   asserted as it is. If the coin holds more, that goes to the new coin, so nothing more goes
//!   to the fee. This is what a signature for every coin of a puzzle is for: one that sweeps
//!   them, or pays out and returns the change. A value that the asserted amount is only
//!   computed from doesn't count: with `a + b` asserted, `a - spent` is the same when the coin
//!   holds more.
//!
//! Each of the four is a binding of a flow in the region that it's built in, so what's said on
//! every path through a region is one more must-set over the same regions, and an assertion in
//! one branch of an `if`, in a loop that may not run, or in what a fold or a recursion may drop
//! (`Asserted::kept`) says nothing on the other paths. Only a struct in true output position
//! says something; a signature is reported wherever it may be output. A condition that's written
//! inside of a const expression is one like any other: the walk follows what's written there,
//! not the pairs and atoms that it evaluates to.
//!
//! What's written in a const expression isn't code that runs when the coin is spent, though,
//! so the walk only looks for conditions there, for all six lints (`Walker::in_const`):
//!
//! - A const expression that writes no struct initializer, in itself or in anything that it
//!   calls or names (`Walker::writes_struct`), has no condition to find. It's walked as its
//!   result, which is data, and so is a call like that inside of a const expression that
//!   writes one. The calls that compute an atom aren't looked into, however many there are.
//! - In one that writes a struct initializer, every value is a constant: it holds nothing
//!   from the solution and nothing that's curried, and it isn't worked out again from what
//!   it's written as.
//! - Nothing there is passed through. A call of an `extern fn`, or of a callee that's
//!   computed, was made when the puzzle was compiled, and what it returned is in the program
//!   as data that nobody chooses when the coin is spent.
//! - A field that's read from a const expression (`const { plan }.own`, also through a
//!   binding, a constant, an argument, or what a helper returns) is what's written for it
//!   there, as for a struct that's written without `const`. Only that field is output. An item
//!   of a list that a helper is given in a const expression (`first_of(const { [..] })`) is
//!   read like an item of a list that's written without `const` too (`Walker::written_arg`).
//!
//! A function that a const expression evaluates to, and that's called when the coin is spent,
//! isn't a part of this: the call is outside of the const expression.
//!
//! Three of the four say what the coin holds by themselves, whatever another path says, and
//! share one flow (`(amount said)`): the path with a cosigner needs the cosigner, the one with
//! a signed amount needs a signature over that amount, and the one with a coin for what's left
//! sends nothing more to the fee. An amount that the puzzle fixes is different. It only says
//! that the coin holds *that* amount, and unsigned solution data can pick between two branches
//! that fix different ones: `if big { AssertMyAmount { amount: 1000 } } else { AssertMyAmount {
//! amount: 1 } }` asserts an amount on every path, and a signature for the coin that holds 1
//! still spends the one that holds 1000. So each fixed amount is a flow of its own, named by
//! which amount it is (`fixed_amount_key`): the atom that it's written as, through bindings,
//! constants and const expressions; else the part of a `#[curried]` parameter that it reads,
//! by where it's laid out, so that another layout's name for the same part is the same and the
//! same name in another layout isn't; else the value's identity (`Walker::identity`). The
//! amount in a `coinid` is an amount like one that's asserted directly, and an id that isn't
//! written as a `coinid` is a coin of its own. Two branches that fix different amounts then
//! have nothing in common, and the must-set of the region around them is empty.
//!
//! That covers a signature that's output next to the `if`. One that's output inside of each
//! branch has a must-set of its own on each path, so the signatures that may be output are also
//! compared with each other. A signature is as valid on another path that asks for one of the
//! same kind (the opcodes append different constants, so one kind is never valid for another)
//! with a message that can be the same. Either every such path has something that says the
//! amount by itself, or all of them fix the same amount. Two messages can't be the same when
//! how they're written says so (`MessageShape`, `shapes_differ`): two different literal atoms,
//! an atom and a pair, or the standard library's `tree_hash` of two trees that differ in such a
//! part, as `tree_hash(("large", payment))` and `tree_hash(("small", payment))` do. Anything
//! else can be the same message: two values from the solution, a tag on one side only, the
//! same message written twice. The keys aren't compared, since two keys can be the same key.
//!
//! The lint isn't about replay as such: a signature that's valid for another coin with the same
//! amount moves nothing to the fee, and an author who signs with `AggSigPuzzle` chooses a
//! signature for every coin of the puzzle.
//!
//! Known limits, on top of the general ones below. Silent where there may be harm: an amount
//! that's computed from the asserted one is taken for what's left however it's computed, and
//! whatever else it's computed from, so `my_amount * 0`, `my_amount % 2`, a hash or a length of
//! it, and a comparison of it that's cast to a number all count, though none of them grows
//! with what the coin holds (an `if` on it that picks between two constants doesn't count); a signature that's
//! valid for a coin of another puzzle (`AggSigUnsafe`, `AggSigParent`) is only judged for this
//! puzzle's own conditions, since the other puzzle isn't seen; a signature that's built by a
//! cast or as a raw pair, passed through from the solution or returned by an inner puzzle isn't
//! examined, and neither is one that's built inside of a function that the puzzle gives to a
//! callee from outside of it; a condition that a const expression gets out of a call that the
//! walk can't follow (an `extern fn`, a callee that's computed there) is data like the rest of
//! its result, and `passthrough_conditions` doesn't report the call either, as it does the
//! same call outside of a const expression; a recursive function's calls after the first aren't examined, so
//! a `#[curried]` parameter of the entrypoint that it's called again with another value for
//! still counts as fixed; an entrypoint whose return type lists no condition element is
//! skipped; and two assertions of amounts that are each signed count on two paths, as they do
//! for one amount that an `if` picks between two signed values, though the signature doesn't say
//! which of the two the coin holds.
//!
//! Extra warnings on safe code: a signature is reported even where nothing is created next to
//! it, such as in a puzzle that only signs for a layer around it, and where the conditions that
//! it signs assert the coin's id themselves, which the puzzle doesn't require of them; checks
//! inside of the program (`assert my_amount == 1`) aren't seen; an amount that's fixed, but
//! passed to a helper that builds the assertion, or computed by a function that takes
//! parameters, isn't known to be fixed, since a parameter of a helper holds whatever it's
//! called with; a fixed amount in a `coinid` that's reached through a helper isn't either; an
//! asserted amount that's computed from signed values isn't known to be signed; a value that's
//! read by another layout than it's asserted in isn't known to be the asserted one, even where
//! both read the same place; what the walk
//! doesn't recognize as signed isn't signed here either, such as a value that's cast to `Any`
//! where it's hashed (`tree_hash((my_amount as Any, payment))`); a
//! signature for this coin that every run of a recursion ends with, in its base case, isn't
//! seen to be output on every path, and neither is one in a loop that always runs; a key
//! that comes out of a call that can't be seen into isn't trusted; and what an inner puzzle
//! signs, asserts or creates isn't known. And where the paths are compared: a branch that a
//! signed value or a `#[curried]` flag picks is still a branch, so two different fixed amounts
//! in its two arms are reported though the signature, or the puzzle hash, says which arm (an
//! `if` on a curried flag *inside* of the amount isn't); the same fixed amount that's computed
//! twice (`vault.low + 1` in both branches) isn't known to be the same, unless it's bound once;
//! two signatures on two paths are taken for the same one unless their messages are written
//! with different literal tags in a `tree_hash`, so a tag that's concatenated, a message that's
//! a helper's parameter, and two different keys are all compared; a signature that's a struct
//! update of another one (`AggSigPuzzle { ...template, public_key }`) holds its message in
//! what's spread, where its key could be, so its key isn't trusted; a branch only counts
//! as failing the spend where it ends in a `raise`, or in a call of a function that's named
//! there and always raises, also as what a `return` returns (`return refuse();`), not where a
//! list has an item that raises or a call is given one, and no deeper than a helper that calls
//! a helper; that's for what a branch outputs, and not for a value that a helper works out, so
//! an early `return` of what always raises (`if k == 1 { return no(); } m`) is still a value
//! that the helper may return, and an amount that's the asserted one on every other path isn't
//! known to be it, in the coin for what's left or in the assertion of a signed amount (with
//! `raise "no";` in its place, or with a `return` in both branches of the `if`, it is), and
//! a field that's read from a struct that such a helper returns isn't resolved, so an
//! assertion in it says nothing and a signature in another field is reported (with a `raise`
//! there, the field is resolved; see the general limits); a const expression that picks
//! between two structs with an `if` is walked as the `if`, both branches, and a field that's
//! read from it isn't resolved, so all of both structs is taken to be output; and a const
//! expression whose conditions are written in more calls than the step budget covers is
//! reported as out of budget, like the same code without `const`, where its result is small.
//!
//! Known limits, all over- or under-approximations in one direction or the other:
//! - Data flow only, not control flow: which conditions a solution value *selects* (the
//!   branches of an `if` it controls) isn't tracked, only the data that flows into the fields
//!   of the conditions that are built.
//! - Conditions passed through from an inner puzzle (a function-typed parameter's results) are
//!   reported by the `passthrough_conditions` lint, which this walk also feeds (see
//!   `PassthroughCondition`); here they surface only as unknown flows attributed to the parameter
//!   the call's arguments derive from. The arguments of a call whose callee's body can't be seen
//!   (a function-typed parameter, an `extern fn` loaded from a hex file, an unresolvable callee)
//!   are walked for uses only: the callee may output what it's given, so solution data flowing
//!   into the conditions built for it is reported — but the callee may also drop them, so a
//!   signature among the arguments binds nothing.
//! - Recursive calls are cut where the function is already being walked: deeper iterations'
//!   conditions aren't examined, so the arguments' solution data is reported as reaching the
//!   output through an unexamined recursive call (conservative — it may be bound). The
//!   arguments are walked too, marked as from-cut: a signature among them (an accumulator that
//!   carries one, say) covers the cut itself only when, at every enclosing cut, the callee
//!   forwards the argument on its recursing path (the argument evaluates to a value containing
//!   the parameter on every path), outputs it on every exit path — a base case that drops
//!   the accumulator, or a recursion that replaces it, leaves the signature signing nothing —
//!   and the signature itself is built on every path through the argument walk (one added on
//!   a single branch of an `if` in the argument, in a helper that returns early without
//!   signing, or in a loop body that may not execute signs nothing on the paths that skip
//!   it). References inside a recursive call's argument walk count as output evidence only
//!   for the argument of the same parameter: the callee may drop an argument, so passing the
//!   accumulator to a parameter it ignores proves nothing. The parameter match is by symbol,
//!   so through mutual recursion (different parameter symbols) such references don't count
//!   (fail-closed noise). A compiler-generated
//!   loop's own recursion is covered by induction instead when every use in the body is bound
//!   at every depth; the loop's base case (the branch that doesn't recurse) executes exactly
//!   once on every run, so its bindings — a signature in a tail appended after a spread loop,
//!   say — cover the whole body, but only when the recursing branch outputs the recursive
//!   result unconditionally (a map loop's spread): a fold's accumulator reaches the output
//!   only on the paths that reference it, so a fold's base-case bindings cover nothing
//!   (conservative — a fold that keeps its accumulator on every path is reported).
//! - What a function builds for a call of itself is that call's to output or to drop, so a read
//!   of a fold's result so far in such a value is of nothing that's known to be kept
//!   (`Walker::in_built_args`, which the assertions of a recreated coin's amount need). What a
//!   fold's body binds depends on that read too: a fold that hands its result so far to a helper
//!   which gathers it in an accumulator of its own, such as `...onto(notes, so_far)` with
//!   `onto(cs.rest, [cs.first, ...so_far])` as the helper's call of itself, isn't known to keep
//!   what the iterations before built, so a signature in its body binds nothing there. Each
//!   payment that the body signs is reported as unsigned, and so are the signed message and the
//!   loop's own recursive call, next to the helper's recursive call, which is reported either
//!   way (false positives, on a program that already has a warning). With a helper that passes
//!   the result on as it is (`[cs.first, ...onto(cs.rest, so_far)]`) only the helper's own call
//!   is reported, and a signature over the whole list, outside of the fold, covers all of it.
//! - In-program checks aren't recognized as binding: `assert tree_hash(x) == CURRIED_HASH`
//!   does bind `x`, but the analysis doesn't see it, so such values are reported (false
//!   positives, not false negatives).
//! - Only the standard library's `tree_hash` and coin ids are recognized as structural hashes;
//!   `sha256` of a single value also binds it, but is treated as non-structural (conservative).
//! - A signature under a key that is itself bound (a delegated key, signed via `tree_hash`)
//!   is still treated as untrusted, since the key's own flows are solution data (false
//!   positives).
//! - Partial-commitment signatures (`AggSigAmount`, `AggSigPuzzle` and friends) commit to only
//!   part of the coin's data, so their signatures replay across coins matching that part; they
//!   are treated as binding like any `AggSig*` (a known under-approximation of the attack
//!   surface, kept so the lint stays useful).
//! - A struct spread (`...base`) in a condition initializer is reported as the field `(spread)`,
//!   since which fields the spread provides isn't tracked; a spread in an `AggSig*` initializer
//!   makes the key untrusted (conservative). A named spread field (`...message: v`) splices its
//!   value into the output, so only its first element lands in the slot the opcode reads: the
//!   whole value never binds, and a spread in the key slot makes the key untrusted.
//! - A list item that is a pair with an atom first (`(1, AggSigMe { .. })`, the atom literal
//!   or atom-typed) is a condition whose opcode is that atom — a Remark whose memo holds the
//!   rest — so nothing inside the rest binds; the same holds for an item that is itself a
//!   list. Item position is marked through bindings, calls, if-expressions, casts and
//!   parameter field accesses, but not into a tuple the entrypoint returns whole: conditions
//!   nested anywhere in the return type are treated as output (see `condition_elements`).
//! - A field access on a parameter follows the argument's field precisely, so a signature inside
//!   an argument still binds; when the argument isn't a visible literal the base is walked
//!   whole, uses only (conservative).
//! - A `return` inside a let or expression statement is a compile error, so those paths are
//!   not walked; a control chain whose paths can't be extracted is walked whole, uses only
//!   (conservative).
//! - A `return` of what always raises (`return refuse();`) fails the spend, so it's no path
//!   that outputs anything (`always_raises`). Where a function's result is worked out as a
//!   value (`unleft_body`, `returned_values`, `Walker::block_value`), an early one is still a
//!   path that returns something: `if k == 1 { return no(); } m` isn't known to return `m` on
//!   every path, as it is with `raise "no";` there, or with a `return` in both branches of the
//!   `if`. What a rule asks of a value on every path isn't known then, such as that the amount
//!   of a coin is built from the asserted one (`unsigned_fee`, `unchecked_recreate`). And
//!   where a field is read from what a function returns (`returned_struct_fields`), a `return`
//!   of a call is a path with no struct to find the field in, so the field isn't resolved and
//!   the result is walked whole, uses only. Extra warnings on safe code, and never fewer: a
//!   path too many only adds a value that the function isn't known not to return, and a
//!   result that's walked whole holds every signature that the field does.
//! - The return-type walk treats the entrypoint's own union as walked members rather than an
//!   element, so a plain struct wrapper (`Out | nil`) is looked inside instead of read as a
//!   condition; it is depth-capped (about 60 nested cells) and node-capped at 4096, and the
//!   depth cap overflows FAIL-OPEN: a condition element nested deeper than the cap is not
//!   collected, so solution data flowing into it is not flagged (a known false negative;
//!   flipping it to fail-closed would warn on ordinary `List` types that reach the cap).
//! - Bindings are followed where they're referenced, whatever the lowering does with them, and
//!   the length of a value (`.length`) keeps its taint, extended by `length`, non-structurally.
//! - A diamond of calls, each calling the next twice, is walked once per call site in the
//!   structure walk, which is exponential in the depth of the diamond (the value walk is
//!   memoized); a step budget and a taint-set cap stop runaway walks, overflowing fail-loud
//!   with a "(budget exceeded)" finding per solution parameter. The value of a call whose callee
//!   is one of two functions is evaluated for both, so a chain of helpers that each choose
//!   between the two of the level below (`let f = if k > 0 { g } else { h }; f(x)`) doubles at
//!   every level too, and runs out of budget at 13 levels. A function that calls itself, returns
//!   a struct, and reads another field of what the call inside returned than the one that's walked
//!   has its whole body walked once more for what it uses (see `Walker::rewalking`), with what the
//!   functions that it calls return walked whole there: a chain of such functions, each using the
//!   next one's result, costs the square of its length for each of them, and runs out of budget
//!   at 11.
//! - A binding reached through a parameter's argument walk proves only that the parameter is
//!   evaluated, not that the argument is output: in a loop's base case the parameter holds the
//!   accumulated value, so such bindings are kept out of the base-case extension (a signature
//!   passed into a fold's initial accumulator is reported unless the body keeps it).
//! - A function-typed parameter callee is treated as a known inner puzzle only when passed
//!   through (its argument is itself a parameter or an external); an argument that computes
//!   the function — an if-selected or computed callee — is reported as an unauditable call.
//! - Type-guard narrowing is a compiler-level concept with no HIR node of its own: after
//!   `let s: Any = S1 { a: x, b: y }; if s is S2 { ... s.a ... }`, the field access reads the
//!   narrowed type's slot while the analysis resolves it through the S1 constructor. This is
//!   a known FALSE NEGATIVE, accepted explicitly: a signature over one field can appear to
//!   cover another field's slot (signing `x` while paying `s.a`, which is really `y`), and
//!   the analysis stays silent. Reaching it needs a union-typed value narrowed by a type
//!   guard (an `Any`-typed value or a declared union such as `S1 | S2`); a sound fix needs
//!   slot-position paths, which the path model does not have. A struct that's narrowed to a
//!   condition is examined like one that's cast (see `Walker::see_type`).
//! - A loop over a cons-built list whose items are different fields of one struct (such as
//!   `(sol.a, (sol.b, nil))`) can warn on the recursive call even when the body signs its item
//!   at every depth: the induction matches bindings and uses by path, and the depth-0 item's
//!   path (a field name) does not prefix the next item's. Fail-closed noise, accepted.
//! - An entrypoint whose return type has no condition element — `Any`, `List<Any>`, a raw
//!   condition pair, or a named struct/tree-struct type whose fields hold none (for example a
//!   tree struct with an `Any` field that holds the rest of the output list) — cannot
//!   classify any candidate as a condition, so the walk is skipped and nothing is reported:
//!   solution data flowing into such returns is not flagged here (a known false negative; the
//!   return type should name its conditions).
//! - A parameter reference inside any enclosing struct's fields isn't recorded as output
//!   evidence for the from-cut exit check (the walk can't yet tell a condition struct, whose
//!   fields are data, from a plain returned struct, whose conditions field is spliced into
//!   the output): a safe recursion wrapped in a returned struct's field (`Out { conditions:
//!   go(..) }`) warns on the cut. Fail-closed noise, accepted.
//! - A map loop that re-emits its input list's items unchanged (`[...for c in cs { c }]`)
//!   warns on the loop's recursive call even when the list is signed: the induction matches
//!   bindings and uses by path, and the item's flows reach the cut through the loop
//!   parameter rather than a body construction. Fail-closed noise, accepted.
//! - A fold only outputs what its body keeps. A signature in the list that it iterates over doesn't
//!   bind, since the body can drop the results of the other items. One in its initial value, or that
//!   an iteration builds, only binds if every iteration that outputs any of the result so far keeps
//!   the part with the signature where it is, or builds the same signature again (see
//!   `Walker::exit_loop`). If an iteration adds something before it, the others have to keep the
//!   whole list, since they'd find it somewhere else, and so do they if it's cast to another
//!   layout. A fold that outputs only the item with the
//!   signature, that moves the signature to another field of its state, or that builds it for one
//!   item and drops a part of the result for another, warns on fully signed code. Fail-closed
//!   noise, accepted.
//! - A condition written as a raw pair with a literal opcode (`[(51, (ph, (x, nil)))]`, or the
//!   same pair whose arguments come from a struct initializer, `(51, R2 { p: ph, amt: x })`,
//!   including an enum variant as the opcode, or a literal-opcode struct initializer cast to a
//!   tuple type or a named struct in a returned struct field, `(Pay { op: 51, .. } as (Int, (Bytes32, (Int, nil))))`)
//!   is recognized for item position but its fields are never examined — candidates come from
//!   struct initializers in condition position only — so solution data flowing into a raw pair's
//!   slots is not flagged (a known false negative; conditions should be written as struct
//!   initializers).
//! - A struct cast to a condition is examined, but never binds, whether it's cast with `as` or
//!   `unchecked_cast` or narrowed from a union. Which structs those are is read from the types that
//!   the walk sees the same value as (see `Walker::see_type` and `cast_conditions`). If a loop
//!   casts its own result, the same struct is examined where it isn't cast too (fail closed). A
//!   tuple cast to a condition is only examined as far as it's made of structs, or in a struct's
//!   field. A struct is found inside of a list, tuple or struct whose own type doesn't say that it's
//!   there, such as a `List<Any>` or a generic function's `List<T>`, by the same part of the types
//!   that the whole value is read as (see `Walker::read_part`).
//! - The fields of a `tree struct` or a `tree enum` aren't laid out as a list, so a field can be a part
//!   of an item: the first item of `((a, b), (c, d))` is `(a, b)`, whose opcode is `a`. What's in such
//!   a field is data, so it doesn't bind (see `Slots`), and neither does what's in a part that the
//!   type it's output as says is an atom. The end of the list doesn't have to be typed as one, since
//!   an `Int` or an `Any` can be nil too (see `may_be_spine`), so a returned tuple such as
//!   `((Int, Condition), Int)` doesn't bind either (fail closed).
//!   A struct isn't always a pair either: if its only field is spread it's laid out as that field, and
//!   an enum without any fields is only its discriminant, so both can be an opcode or the end of a
//!   list (see `may_be_atom`).
//! - What a signature or an assertion binds is the field that's laid out in the slot the opcode
//!   reads, not the first or second one that's declared, which can hold more than the slot if the
//!   variant is laid out as a tree (see `Classified::fields`).
//! - Two distinct destructured parameters that reach the same condition site through the same path
//!   (`a` and `c` in `(a, b): (Int, Int), (c, d): (Int, Int)`) share the display name
//!   `(destructured parameter)`, so the lint reports one warning instead of two (fail-closed: the
//!   site is still reported, just under-counted).
//! - A function cast to a type that lays out its parameters or its result differently isn't
//!   looked into, since its fields would be read by the wrong names: the call is reported as one
//!   the analysis can't see into. Types too deep to compare count as different (conservative).
//! - Inside of a fold's body, the state from the iteration before may come from any iteration, so
//!   a read of one field carries the solution data of all of them, non-structurally.
//! - A tuple whose elements are both lists (`((Int, List<C>), List<C>)`), or the same shape with
//!   an enum discriminant or spread-only struct in place of the `Int`/`List<C>` slots
//!   (`((K, NL), List<C>)` with `NL { ...l: List<C> }`), is not read as the output list on chain,
//!   so a signature in its first element can bind when it sits in a Remark's memo; this warned
//!   before the shape refactor and is silent now (a known false negative). The same goes for a
//!   returned struct whose first output element is a Remark holding the signature in its memo —
//!   for example an `Any`-typed field holding `[1, sig]`, where the initializer's field values are
//!   walked and the signature binds even though on chain it is inert memo data. The same goes for
//!   a struct with a list in a field that's a part of an item. Ten or more nested union aliases
//!   likewise degrades to Unknown and stays silent (a known false negative).
//! - Fail-closed noise, accepted: a union holding `Condition | List<Condition>` inside a
//!   tuple or struct field warns on fully signed code; an `Ok | Err` union whose shared
//!   field is a list in one variant and a single condition in the other warns; a recursive
//!   struct with a spread tail returned whole (`struct L { h: Condition, ...t: L | nil }`)
//!   warns on fully signed code; a struct update (`Out { ...base, s: 2 }`) on fully signed
//!   conditions warns, including signing the updated struct and paying one of its copied
//!   fields; and an optional struct in a tuple or struct field (`(Int, Out | nil)`,
//!   `Out { o: Out | nil }`) warns on fully signed code. Every enum in the return type counts as
//!   conditions (see `collect_elements`), so an enum that's data in a returned struct or tuple
//!   (`State { act: Act::Foo { v: x }, conditions }`) warns too, whatever its discriminant.
//!   A narrowing whose guard is always true warns on the branch that never runs
//!   (`let v: Pay | Condition = Pay { .. }; if v is Pay { nil } else { [v] }`) — the analysis
//!   does not constant-fold guards (fail-closed noise, accepted). Reading a field of a struct
//!   returned by a helper (`let c = payment(ph, x); c.puzzle_hash`) blames everything that's
//!   passed to the helper, such as `x`, rather than only the field's actual source, because
//!   `block_value` forgets the returned struct's fields — it only over-reports (fail-closed
//!   noise, accepted).
//! - A field that's read through `unchecked_cast` is the same one as another only when both are
//!   read by the same layout (see `Value::view`). Through `as`, signing only a field doesn't bind
//!   it (fail closed).
//! - An `Any`-typed struct field is only looked inside for structs that are cast to a condition,
//!   either through the field or with the struct that has it (a known false negative otherwise). A
//!   tuple cast to a struct inside a nested union is likewise not followed (a known false negative).

use std::cell::RefCell;
use std::collections::{HashMap, HashSet};
use std::hash::{Hash, Hasher};
use std::rc::Rc;

use rue_diagnostic::{SourceKind, SrcLoc};
use rue_types::{AtomRestriction, DISCRIMINANT_FIELD, FieldShape, Type, TypeId, TypePath};

use id_arena::Id;

use super::singleton_parity::{SingletonParity, singleton_parities};
use crate::{
    BinaryOp, Block, ConstExpr, Database, FieldKind, FunctionKind, FunctionSymbol, Hir, HirId,
    Statement, StructInitializer, Symbol, SymbolId, UnaryOp, control_may_return,
};

/// How deep fields are resolved through constructors and bindings, past which a field access
/// extends the base's paths instead.
const FIELDS_DEPTH: usize = 8;

/// How deep the exit and raise searches look into nested blocks.
const EXIT_DEPTH: usize = 8;

/// How deep callee resolution looks through bindings, constants, casts and arguments.
const CALLEE_DEPTH: usize = 8;

/// The most walk and value steps the analysis of one entrypoint takes before it stops and
/// reports that its results may be incomplete. Without a bound, a chain of calls that each
/// pass on several lambdas is followed once for each way through it, which is exponential.
const STEP_BUDGET: usize = 100_000;

/// The most solution-data entries a single value may carry before it is truncated and marked
/// unknown (fail loud, see `value_of`).
const TAINT_CAP: usize = 256;

/// The most type nodes the return-type walk visits before it overflows (fail closed, see
/// `collect_elements`).
const COLLECT_NODE_CAP: usize = 4096;

/// The opcodes of the cross-spend communication conditions whose fields are neither reported nor
/// treated as binding by the malleable findings (see the module docs): `AssertCoinAnnouncement`,
/// `AssertPuzzleAnnouncement`, `AssertConcurrentSpend`, `AssertConcurrentPuzzle` and
/// `ReceiveMessage`. The first argument of the first four is examined by the `unbound_announcement`
/// lint (see `ANNOUNCEMENT_ASSERTIONS` and `CONCURRENT_ASSERTIONS`); `ReceiveMessage` is not
/// examined by any lint. See `std/conditions/types.rue`.
const DEFERRED_OPCODES: &[i64] = &[61, 63, 64, 65, 67];

/// The opcodes of the conditions that assert an announcement: `AssertCoinAnnouncement` and
/// `AssertPuzzleAnnouncement`, whose first argument is `sha256(announcer + message)`.
const ANNOUNCEMENT_ASSERTIONS: &[i64] = &[61, 63];

/// The opcodes of the conditions that assert that another coin is spent alongside this one:
/// `AssertConcurrentSpend` and `AssertConcurrentPuzzle`, whose first argument is that coin's id or
/// puzzle hash.
const CONCURRENT_ASSERTIONS: &[i64] = &[64, 65];

/// The opcode of `CreateCoin`, whose first argument is the new coin's puzzle hash and whose
/// second is its amount.
pub(super) const CREATE_COIN: i64 = 51;

/// The opcode of `AssertMyCoinId`: an id that's built with `coinid` says what the coin's puzzle
/// hash and amount are.
const ASSERT_MY_COIN_ID: i64 = 70;

/// `AssertMyParentId`: asserts the id of the coin that created the spent coin.
const ASSERT_MY_PARENT_ID: i64 = 71;

/// The opcode of `AssertMyPuzzleHash`.
const ASSERT_MY_PUZZLE_HASH: i64 = 72;

/// The opcode of `AssertMyAmount`.
const ASSERT_MY_AMOUNT: i64 = 73;

/// The opcodes of the `AssertMy*` conditions, which pin a field to the coin's actual property:
/// `AssertMyCoinId` through `AssertMyBirthHeight`.
const PIN_OPCODES: &[i64] = &[70, 71, 72, 73, 74, 75];

/// The opcodes of the `AggSig*` conditions, `AggSigParent` through `AggSigMe`.
const AGGSIG_OPCODES: &[i64] = &[43, 44, 45, 46, 47, 48, 49, 50];

/// The opcode of `AggSigUnsafe`, which commits to no coin data and so never binds.
const AGGSIG_UNSAFE: i64 = 49;

/// The opcodes of the `AggSig*` conditions whose signed message ends with the coin's amount or
/// with its id, which holds the amount: `AggSigAmount`, `AggSigPuzzleAmount`,
/// `AggSigParentAmount` and `AggSigMe`. Whoever signs one says what the coin holds.
const AMOUNT_SIGNATURES: &[i64] = &[45, 46, 47, 50];

/// The opcodes of the `AggSig*` conditions that say nothing about the coin's amount:
/// `AggSigParent`, `AggSigPuzzle`, `AggSigParentPuzzle` and `AggSigUnsafe`. The same signature
/// is valid for another coin that holds more (see "Signatures that don't say what the coin
/// holds" in the module docs).
const AMOUNT_BLIND_SIGNATURES: &[i64] = &[43, 44, 48, 49];

/// Those of them that are only valid for a coin with the same puzzle hash, and so with the
/// same curried values: `AggSigPuzzle` and `AggSigParentPuzzle`.
const PUZZLE_SIGNATURES: &[i64] = &[44, 48];

/// Where an opcode reads its first argument: a signature's public key, or what's asserted.
const FIRST_ARGUMENT: [TypePath; 2] = [TypePath::Rest, TypePath::First];

/// Where an opcode reads its second argument: a signature's message.
pub(super) const SECOND_ARGUMENT: [TypePath; 3] = [TypePath::Rest, TypePath::Rest, TypePath::First];

/// A field of an output condition that solution data reaches without a signature covering it or
/// an assertion pinning it to the coin.
#[derive(Debug, Clone)]
pub struct MalleableCondition {
    /// The entrypoint parameter the data comes from.
    pub parameter: SymbolId,
    /// The path from the parameter to the value, as field names (`first`, `puzzle_hash`, …);
    /// empty for the parameter itself.
    pub path: Vec<String>,
    /// The name of the condition variant, such as `CreateCoin`. For an unexamined recursive
    /// call, the callee's name.
    pub condition: String,
    /// The field of the condition the data flows into, or `(spread)` for a struct spread, or
    /// `(recursive call)` for solution data passed to a recursive call whose deeper iterations
    /// aren't examined.
    pub field: String,
    /// Where the condition is constructed.
    pub srcloc: SrcLoc,
}

/// Where conditions that are passed through to the output come from: a value that holds
/// conditions the puzzle did not build.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum PassthroughSource {
    /// An unmarked entrypoint parameter, or a part of one, output as conditions as it is. Whoever
    /// provides the solution chooses them, so they are reported unless a trusted signature covers
    /// them or an assertion pins them to the coin.
    Solution {
        parameter: SymbolId,
        path: Vec<String>,
    },
    /// The result of calling a function that is itself solution data (an unmarked function-typed
    /// parameter, or a function read out of the solution), output as it is. Reported unless the
    /// function value is bound.
    SolutionPuzzle {
        parameter: SymbolId,
        path: Vec<String>,
    },
    /// The result of calling a `#[curried]` function-typed parameter — a trusted inner puzzle,
    /// fixed when the coin is created. Reported unless the puzzle looks at the result.
    InnerPuzzle { parameter: SymbolId },
    /// The result of calling an `extern fn` loaded from a file, output as it is. Reported unless
    /// the puzzle looks at the result.
    External { function: SymbolId },
    /// The result of a callee the analysis can't resolve (an if-selected or computed callee) that
    /// carries no solution data, output as it is. Reported unless the puzzle looks at the result.
    Computed,
}

/// A condition, or list of conditions, the puzzle did not build that reaches the output as it
/// is — the finding the `passthrough_conditions` lint reports.
#[derive(Debug, Clone)]
pub struct PassthroughCondition {
    pub source: PassthroughSource,
    /// A single item of the output list, rather than the list or the rest of one.
    pub item: bool,
    pub srcloc: SrcLoc,
}

/// Which part of what a condition asserts about another spend is built from the solution alone.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum UnboundPart {
    /// The coin id or puzzle hash that an announcement is expected from: what's hashed first.
    Announcer,
    /// The message that's expected: what's hashed after the announcer.
    Message,
    /// The whole id: both of its parts, or an id that isn't written as a hash of the two.
    Id,
    /// The coin id or puzzle hash of an `AssertConcurrentSpend` or `AssertConcurrentPuzzle`.
    Spend,
}

/// An assertion about another spend that isn't bound: a part of what it asserts carries solution
/// data, and nothing that whoever provides the solution can't choose.
#[derive(Debug, Clone)]
pub struct UnboundAnnouncement {
    /// The name of the condition variant, such as `AssertCoinAnnouncement`.
    pub condition: String,
    /// The condition's opcode.
    pub opcode: i64,
    pub part: UnboundPart,
    /// The solution data the part is built from: each entrypoint parameter and the path from it to
    /// the value, sorted by parameter and path.
    pub flows: Vec<(SymbolId, Vec<String>)>,
    /// Where the condition is constructed.
    pub srcloc: SrcLoc,
}

/// How a `CreateCoin` is recognized as one that recreates the coin.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum RecreateKind {
    /// Its puzzle hash is a value from the solution that's pinned to the coin's own puzzle hash,
    /// by an `AssertMyPuzzleHash` or by the `coinid` of an `AssertMyCoinId`.
    Pinned,
    /// Its puzzle hash is computed from a `#[curried]` value: the puzzle's own hash, which it can
    /// only know by being given it when the coin is created, with the state that the new coin has.
    Computed,
}

/// A `CreateCoin` that recreates the coin with an amount that's built from the solution, none of
/// which is asserted to be the amount that the coin holds on every path that outputs it.
#[derive(Debug, Clone)]
pub struct UncheckedRecreate {
    /// The name of the condition variant, such as `CreateCoin`.
    pub condition: String,
    pub kind: RecreateKind,
    /// The solution data the new coin's amount is built from: each entrypoint parameter and the
    /// path from it to the value, sorted by parameter and path.
    pub flows: Vec<(SymbolId, Vec<String>)>,
    /// Where the condition is constructed.
    pub srcloc: SrcLoc,
}

/// A signature that doesn't say what the coin holds, output on some path with nothing else that
/// does: the finding that the `unsigned_fee` lint reports.
#[derive(Debug, Clone)]
pub struct UnsignedFee {
    /// The name of the condition variant, such as `AggSigPuzzle`.
    pub condition: String,
    /// The condition's opcode: 43, 44, 48 or 49.
    pub opcode: i64,
    /// Where the condition is constructed.
    pub srcloc: SrcLoc,
}

/// A `CreateCoin` that recreates the coin, whatever its amount is: what `singleton_parity` counts
/// (see [`super::singleton_parity`]).
#[derive(Debug, Clone)]
pub(super) struct Recreation {
    /// The struct initializer.
    pub(super) hir: HirId,
    /// The name of the condition variant, such as `CreateCoin`.
    pub(super) condition: String,
    pub(super) kind: RecreateKind,
    pub(super) srcloc: SrcLoc,
    /// What's asserted about the amount that the coin holds, for each way that the struct is
    /// reached: a helper that's called from two branches is walked twice, and each of the two
    /// spends asserts its own amount. Never empty.
    pub(super) walks: Vec<RecreationWalk>,
    /// Whether the amount is, on some path, one that comes out of a call that can't be seen
    /// into: the coin is one that an inner puzzle creates, which the puzzle wraps.
    pub(super) wraps: bool,
}

/// How many walks of one recreation are kept apart. Past that, they're merged into one that
/// asserts what all of them do.
const WALK_CAP: usize = 32;

/// What one walk of a recreation asserts about the amount that the coin holds.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct RecreationWalk {
    /// The values from the solution that are asserted to be the amount that the coin holds, as
    /// they are, on every path that outputs it. Unlike what ties an amount for
    /// `unchecked_recreate`, a value that the asserted amount is only built from isn't one:
    /// `AssertMyAmount { amount: claimed + 1 }` says nothing about whether `claimed` is odd.
    pub(super) own_amounts: Vec<OwnAmount>,
    /// Whether an amount with no solution data in it is asserted on every path that outputs it,
    /// so the puzzle knows what the coin holds without being told.
    pub(super) known_amount: bool,
    /// The struct initializers of the assertions of the coin's amount that are output on every
    /// path that outputs the recreation in this walk. A path through the puzzle that doesn't
    /// build all of them isn't one of this walk's.
    pub(super) assertions: Vec<HirId>,
}

impl RecreationWalk {
    /// What both walks assert, by whichever assertion.
    fn merge(&mut self, other: &Self) {
        self.own_amounts
            .retain(|amount| other.own_amounts.contains(amount));
        self.known_amount &= other.known_amount;
        self.assertions.clear();
    }
}

/// A value from the solution that's asserted to be the amount that the coin holds.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct OwnAmount {
    /// The entrypoint parameter that it's read from.
    pub(super) parameter: SymbolId,
    /// The names of the fields from the parameter to the value, to report it.
    pub(super) path: Vec<String>,
    /// Where the value is laid out in the parameter: the steps that its reads are compiled to.
    /// That's what says whether another read is of the same value, since two layouts can give
    /// one name to different parts. `None` if the walk didn't see every read on the way as
    /// steps, or saw the same names read as different ones, so no check is known to be of this
    /// value.
    pub(super) position: Option<Vec<TypePath>>,
}

/// Where the value at each path of field names (see `Entry::path`) is laid out in its parameter:
/// the steps that the reads along the path are compiled to, noted where a path is extended (see
/// `note_position`). `None` for a path that's read without steps, or as different ones.
type Positions = RefCell<HashMap<SymbolId, HashMap<Vec<String>, Option<Vec<TypePath>>>>>;

/// Notes where the value at a path is laid out, which is being read from the value at `base` by
/// the steps. A path that was noted with other steps before is one whose names don't say where
/// it is: a parameter that's narrowed to one layout here and to another one there has the same
/// names at different places.
fn note_position(
    positions: &Positions,
    parameter: SymbolId,
    base: &[String],
    path: &[String],
    steps: Option<&[TypePath]>,
) {
    let mut positions = positions.borrow_mut();
    let noted = positions.entry(parameter).or_default();
    let from: Option<&[TypePath]> = if base.is_empty() {
        Some(&[])
    } else {
        noted.get(base).and_then(Option::as_deref)
    };
    let position = from.zip(steps).map(|(from, steps)| [from, steps].concat());
    match noted.get_mut(path) {
        Some(known) => {
            if *known != position {
                *known = None;
            }
        }
        None => {
            noted.insert(path.to_vec(), position);
        }
    }
}

/// The findings of one walk over an entrypoint: the malleable conditions, the conditions
/// passed through, the unbound announcements, the unchecked recreations, the broken parity
/// rules and the signatures that don't say what the coin holds, so the lints that report them
/// share the analysis.
#[derive(Debug, Clone, Default)]
pub struct SolutionFlows {
    pub fee: Vec<UnsignedFee>,
    /// The step budget ran out in a function that builds a signature that doesn't say what the
    /// coin holds, so `fee` may be incomplete.
    pub fee_budget_exceeded: bool,
    pub parity: Vec<SingletonParity>,
    /// A step budget ran out in a function that computes the parity of a `CreateCoin`'s amount,
    /// so `parity` may be incomplete: the budget of the parity analysis itself, or that of the
    /// walk that finds the coins that are recreated.
    pub parity_budget_exceeded: bool,
    pub recreate: Vec<UncheckedRecreate>,
    pub unbound: Vec<UnboundAnnouncement>,
    pub malleable: Vec<MalleableCondition>,
    pub passthrough: Vec<PassthroughCondition>,
    /// The step budget ran out, so `passthrough` may be incomplete.
    pub budget_exceeded: bool,
}

#[derive(Clone, PartialEq, Eq, Hash)]
enum CalleeRoot {
    Parameter(SymbolId),
    External(SymbolId),
    Computed,
}

#[derive(Clone)]
enum PassedSource {
    Solution,
    Call(CalleeRoot),
}

struct Passed {
    source: PassedSource,
    taint: Taint,
    region: usize,
    hir: HirId,
    srcloc: Option<SrcLoc>,
    item: bool,
    enclosing: Vec<(HirId, bool)>,
    via: Vec<SymbolId>,
    typed: bool,
    ty: Option<TypeId>,
    in_cast: bool,
}

/// Whether a value of the type can be, or hold, a condition: a variant of the element type is
/// somewhere in it, or the type doesn't say what's in it (`Any`, a generic type, a function). A
/// named struct that isn't a variant is data, even with `Any` fields, unless a cast turns it into
/// a condition (decided after the walk from `cast_conditions`).
fn may_hold_conditions(db: &Database, ty: TypeId, elements: &[TypeId]) -> bool {
    // Whether the type is inside of a struct that isn't a condition, which is data unless it's
    // cast: only a condition that its fields are declared to hold counts there. And whether it's
    // inside of a generic type, whose own `T` is what it's applied to.
    let mut stack = vec![(ty, false, false)];
    let mut visited = HashSet::new();
    while let Some((ty, in_struct, applied)) = stack.pop() {
        if !visited.insert((ty, in_struct, applied)) {
            continue;
        }
        match db.ty(ty) {
            Type::Ref(inner) => stack.push((*inner, in_struct, applied)),
            Type::Alias(alias) => stack.push((alias.inner, in_struct, applied)),
            Type::Union(union) => {
                stack.extend(union.types.iter().map(|&ty| (ty, in_struct, applied)));
            }
            Type::Pair(pair) => {
                stack.extend([pair.first, pair.rest].map(|ty| (ty, in_struct, applied)));
            }
            Type::Struct(struct_) => {
                if is_variant(db, struct_, elements) {
                    return true;
                }
                stack.push((struct_.inner, true, applied));
            }
            Type::Atom(_) | Type::Never => {}
            // The type of an expression or a field, such as `List<Condition>`, isn't substituted yet:
            // the condition is an argument
            Type::Apply(apply) => {
                stack.push((apply.inner, in_struct, true));
                stack.extend(apply.generics.values().map(|&ty| (ty, in_struct, applied)));
            }
            Type::Generic(_) if applied => {}
            _ if in_struct => {}
            _ => return true,
        }
    }
    false
}

/// Whether a type says that a value of it is, or holds, a condition. Unlike `may_hold_conditions`, a
/// type that doesn't say what's in it, such as an `Any`, doesn't count.
fn names_conditions(db: &Database, ty: TypeId, elements: &[TypeId]) -> bool {
    let mut stack = vec![ty];
    let mut visited = HashSet::new();
    while let Some(ty) = stack.pop() {
        if !visited.insert(ty) {
            continue;
        }
        match db.ty(ty) {
            Type::Ref(inner) => stack.push(*inner),
            Type::Alias(alias) => stack.push(alias.inner),
            Type::Union(union) => stack.extend(union.types.iter().copied()),
            Type::Pair(pair) => stack.extend([pair.first, pair.rest]),
            Type::Struct(struct_) if is_variant(db, struct_, elements) => return true,
            Type::Struct(struct_) => stack.push(struct_.inner),
            Type::Apply(apply) => {
                stack.push(apply.inner);
                stack.extend(apply.generics.values().copied());
            }
            _ => {}
        }
    }
    false
}

/// Every reference node reachable from a node, by the symbol it refers to: the body's
/// statements and values, binding and constant values, and function bodies (references, lambdas,
/// nested programs). Used to tell whether the puzzle looks at a value it also outputs.
fn reachable_references(db: &Database, root: HirId) -> HashMap<SymbolId, HashSet<HirId>> {
    let mut references: HashMap<SymbolId, HashSet<HirId>> = HashMap::new();
    let mut visited: HashSet<HirId> = HashSet::new();
    let mut stack = vec![root];
    while let Some(hir) = stack.pop() {
        if !visited.insert(hir) {
            continue;
        }
        let node = db.hir(hir);
        match node {
            Hir::Reference(symbol) => {
                references.entry(*symbol).or_default().insert(hir);
                match db.symbol(*symbol) {
                    Symbol::Binding(binding) => stack.push(binding.value.hir),
                    Symbol::Constant(constant) => stack.push(constant.value.hir),
                    Symbol::Function(function) => stack.push(function.body),
                    _ => {}
                }
            }
            Hir::Lambda(symbol) | Hir::Program(symbol) => {
                if let Symbol::Function(function) = db.symbol(*symbol) {
                    stack.push(function.body);
                }
            }
            Hir::Block(block) => {
                for statement in &block.statements {
                    if let Statement::Let(symbol, _) = statement
                        && let Symbol::Binding(binding) = db.symbol(*symbol)
                    {
                        stack.push(binding.value.hir);
                    }
                }
            }
            _ => {}
        }
        stack.extend(node.children());
    }
    references
}

/// Every function whose body can run when a node is evaluated, as far as the program says: the
/// functions and lambdas that it refers to, through bindings, constants and the bodies of those
/// functions in turn. What a parameter holds isn't known here, so the parameters that are read
/// on the way are returned with them (see `Walker::functions_reached`). The bodies of the
/// functions in `stop` aren't looked into.
fn reachable_symbols(
    db: &Database,
    root: HirId,
    stop: &[SymbolId],
) -> (HashSet<SymbolId>, HashSet<SymbolId>) {
    let mut functions: HashSet<SymbolId> = HashSet::new();
    let mut parameters: HashSet<SymbolId> = HashSet::new();
    let mut visited: HashSet<HirId> = HashSet::new();
    let mut stack = vec![root];
    while let Some(hir) = stack.pop() {
        if !visited.insert(hir) {
            continue;
        }
        let node = db.hir(hir);
        match node {
            Hir::Reference(symbol) => match db.symbol(*symbol) {
                Symbol::Binding(binding) => stack.push(binding.value.hir),
                Symbol::Constant(constant) => stack.push(constant.value.hir),
                Symbol::Function(function) => {
                    functions.insert(*symbol);
                    if !stop.contains(symbol) {
                        stack.push(function.body);
                    }
                }
                Symbol::Parameter(_) => {
                    parameters.insert(*symbol);
                }
                _ => {}
            },
            Hir::Lambda(symbol) | Hir::Program(symbol) => {
                if let Symbol::Function(function) = db.symbol(*symbol) {
                    functions.insert(*symbol);
                    if !stop.contains(symbol) {
                        stack.push(function.body);
                    }
                }
            }
            Hir::Block(block) => {
                for statement in &block.statements {
                    if let Statement::Let(symbol, _) = statement
                        && let Symbol::Binding(binding) = db.symbol(*symbol)
                    {
                        stack.push(binding.value.hir);
                    }
                }
            }
            _ => {}
        }
        stack.extend(node.children());
    }
    (functions, parameters)
}

/// Whether a value of the type can be a function or hold one: a function type is somewhere in
/// it, or the type doesn't say what's in it.
fn may_be_function(db: &Database, ty: TypeId) -> bool {
    let mut stack = vec![ty];
    let mut visited = HashSet::new();
    while let Some(ty) = stack.pop() {
        if !visited.insert(ty) {
            continue;
        }
        match db.ty(ty) {
            Type::Ref(inner) => stack.push(*inner),
            Type::Alias(alias) => stack.push(alias.inner),
            Type::Union(union) => stack.extend(union.types.iter().copied()),
            Type::Pair(pair) => stack.extend([pair.first, pair.rest]),
            Type::Struct(struct_) => stack.push(struct_.inner),
            Type::Apply(apply) => {
                stack.push(apply.inner);
                stack.extend(apply.generics.values().copied());
            }
            Type::Atom(_) | Type::Never => {}
            _ => return true,
        }
    }
    false
}

/// Whether a value of the type can be, or hold, what a function returns for the output: a
/// condition is somewhere in it as far as the type says, or it doesn't say what's in it. A
/// function isn't what it returns, and an atom holds nothing.
fn may_hold_result(db: &Database, ty: TypeId) -> bool {
    let mut stack = vec![ty];
    let mut visited = HashSet::new();
    while let Some(ty) = stack.pop() {
        if !visited.insert(ty) {
            continue;
        }
        match db.ty(ty) {
            Type::Ref(inner) => stack.push(*inner),
            Type::Alias(alias) => stack.push(alias.inner),
            Type::Union(union) => stack.extend(union.types.iter().copied()),
            Type::Pair(pair) => stack.extend([pair.first, pair.rest]),
            Type::Struct(struct_) => stack.push(struct_.inner),
            Type::Apply(apply) => {
                stack.push(apply.inner);
                stack.extend(apply.generics.values().copied());
            }
            Type::Atom(_) | Type::Never | Type::Function(_) => {}
            _ => return true,
        }
    }
    false
}

/// A number for what's hashed (see `Walker::identity`).
fn identity_number(parts: impl Hash) -> u64 {
    let mut hasher = std::collections::hash_map::DefaultHasher::new();
    parts.hash(&mut hasher);
    hasher.finish()
}

/// The solution data of an entrypoint: its parameters not marked `#[curried]`, which whoever
/// provides the solution chooses.
fn solution_parameters(db: &Database, function: &FunctionSymbol) -> HashSet<SymbolId> {
    let mut sources = HashSet::new();
    for &parameter in &function.parameters {
        if let Symbol::Parameter(symbol) = db.symbol(parameter)
            && !symbol.curried
        {
            sources.insert(parameter);
        }
    }
    sources
}

/// The enum whose variants the entrypoint's return type lists, such as `Condition` for
/// `List<Condition>`: the first part of the first pair of the return type, which must be an
/// enum — a union, looking through references and aliases — since conditions are variants of an
/// enum, not plain structs. Also looks inside a returned struct for a field that lists an enum,
/// such as `Out { state, conditions: List<Condition> }`. `None` when the return type has no such
/// element, which silences the analysis rather than misreporting.
fn condition_elements(db: &mut Database, return_type: TypeId) -> (Vec<TypeId>, bool) {
    // Once for the whole type: substituting again at every node would copy all of it each time
    let return_type = rue_types::substitute(db.types_mut(), return_type);
    let mut elements = Vec::new();
    let mut nodes = 0;
    let overflow = collect_elements(
        db,
        return_type,
        &mut elements,
        &mut HashSet::new(),
        0,
        &mut nodes,
        true,
    );
    (elements, overflow)
}

/// Collect every enum anywhere in a type, and every struct bearing a `{discriminant}` field — a
/// single-variant enum, which doesn't lower as a union. Collecting every enum, not just the
/// first, keeps a return type like `(Int, List<Condition>)`, `(List<Condition>, Int)` or
/// `Out { actions: List<Action>, conditions: List<Condition> }` from silencing the lint. A plain
/// struct without a discriminant is not an element, so a returned non-condition struct stays
/// silent. Looking through references, aliases, pairs and struct fields; depth-limited and
/// cycle-safe.
/// Whether a type is a struct, looking through references and aliases.
fn is_struct(db: &Database, ty: TypeId) -> bool {
    let mut current = ty;
    let mut visited = HashSet::new();
    loop {
        if !visited.insert(current) {
            return false;
        }
        match db.ty(current) {
            Type::Ref(inner) => current = *inner,
            Type::Alias(alias) => current = alias.inner,
            Type::Struct(_) => return true,
            _ => return false,
        }
    }
}

/// Whether a type that's applied to generic arguments is a struct, looking through references,
/// aliases and the generic aliases that apply it in turn (`type Paid<T> = Payment<T>`).
fn is_generic_struct(db: &Database, ty: TypeId) -> bool {
    declared_struct(db, ty).is_some()
}

fn collect_elements(
    db: &mut Database,
    ty: TypeId,
    elements: &mut Vec<TypeId>,
    visited: &mut HashSet<TypeId>,
    depth: usize,
    nodes: &mut usize,
    top: bool,
) -> bool {
    // Deeply nested return types are walked through: the node cap below bounds the work, and
    // cutting at a fixed depth would silently miss conditions nested deeper than it.
    if depth >= 64 {
        return false;
    }
    // A recursive type walk can be exponential: `substitute` allocates fresh nodes, so the
    // visited set keys on the semantic id, which is stable, and a node cap stops runaway walks.
    // Overflow fails closed: the caller treats every struct as a condition rather than
    // silently missing elements.
    *nodes += 1;
    if *nodes > COLLECT_NODE_CAP {
        return true;
    }
    if !visited.insert(resolved_type(db, ty)) {
        return false;
    }
    // Clone the node, so the arena can be borrowed mutably to resolve field types below.
    let mut overflow = false;
    match db.ty(resolved_type(db, ty)).clone() {
        Type::Union(union) => {
            // A union whose members include a struct is an element type — an enum, or a union
            // of output structs, whose fields are condition data on chain. A list is a union
            // of nil and a pair, which is not an element itself — its members are walked
            // instead, to find the element type the list holds. A plain struct that is the
            // list's element directly is not an element (see the `NotACondition` fixture).
            //
            // The function's own return type is the exception: a union there is never an
            // element itself — its members are walked, so a plain struct wrapper (`Out | nil`)
            // is looked inside for the conditions it holds rather than treated as a condition
            // (which would stop the signatures inside it from binding). An enum's variants
            // still collect, through the struct arm's discriminant rule.
            if !top && union.types.iter().any(|&member| is_struct(db, member)) {
                elements.push(ty);
                // A list among the members holds conditions of its own, which aren't members
                // of the union
                for member in union.types {
                    if !is_struct(db, member) {
                        overflow |= collect_elements(
                            db,
                            member,
                            elements,
                            visited,
                            depth + 1,
                            nodes,
                            false,
                        );
                    }
                }
            } else {
                for member in union.types {
                    overflow |=
                        collect_elements(db, member, elements, visited, depth + 1, nodes, false);
                }
            }
        }
        Type::Pair(pair) => {
            overflow |=
                collect_elements(db, pair.first, elements, visited, depth + 1, nodes, false);
            overflow |= collect_elements(db, pair.rest, elements, visited, depth + 1, nodes, false);
        }
        Type::Struct(struct_) => {
            if struct_.fields.contains(DISCRIMINANT_FIELD) {
                // A single-variant enum, which doesn't lower as a union.
                elements.push(ty);
            } else {
                for field_type in shape_field_types(db, &struct_).into_iter().flatten() {
                    overflow |= collect_elements(
                        db,
                        field_type,
                        elements,
                        visited,
                        depth + 1,
                        nodes,
                        false,
                    );
                }
            }
        }
        _ => {}
    }
    overflow
}

/// Whether the variant, by its declared type, is a member of the element type, looking through
/// references, aliases and unions. The declared types are compared rather than the nodes
/// themselves, since substituting and unwrapping a type allocates fresh nodes.
fn is_member(db: &Database, ty: TypeId, variant: TypeId, visited: &mut HashSet<TypeId>) -> bool {
    if !visited.insert(ty) {
        return false;
    }
    match db.ty(ty) {
        Type::Ref(inner) => is_member(db, *inner, variant, visited),
        Type::Alias(alias) => is_member(db, alias.inner, variant, visited),
        Type::Union(union) => union
            .types
            .iter()
            .any(|&member| is_member(db, member, variant, visited)),
        Type::Struct(struct_) => struct_.semantic == variant,
        _ => false,
    }
}

/// One solution-data flow: the entrypoint parameter it comes from, the path of field accesses
/// from the parameter to the value, and whether the derivation is structural — projections,
/// construction and `tree_hash` preserve it; arithmetic, comparisons, length, concatenation,
/// externals and value-level `if`s break it, since the inputs can change while the derived
/// value stays the same.
#[derive(Clone, PartialEq, Eq, Hash)]
struct Entry {
    parameter: SymbolId,
    path: Vec<String>,
    structural: bool,
    /// Set when the value derives from compiler-generated loops' parameters: one root per
    /// enclosing loop, outermost first — the loop function and the path of that loop's
    /// parameter value (the base the iteration `rest`s insert after). Bindings and uses that
    /// share the root stack shift together through the iterations, which is what makes the
    /// loop induction in `loop_binding_covers` sound; an entry with an empty stack is the same
    /// at every depth.
    loop_root: RootStack,
}

/// The loop roots of a taint entry, outermost first. Empty means the value is the same at
/// every iteration depth.
type RootStack = Vec<(SymbolId, Vec<String>)>;

/// The solution data a value derives from.
type Taint = HashSet<Entry>;

/// The same flows with the structural flag dropped, for uses (a use derived non-structurally
/// from a bound value is still bound: changing the value would break the signature or
/// assertion).
/// A bound flow: the parameter, the path, and the loop root stack (see `Entry::loop_root`).
type Flow = (SymbolId, Vec<String>, RootStack);
type Flows = HashSet<Flow>;

/// Mark every entry as non-structural.
fn derived(taint: Taint) -> Taint {
    taint
        .into_iter()
        .map(|entry| Entry {
            structural: false,
            ..entry
        })
        .collect()
}

/// Whether `bound` is a prefix of `path`, component by component.
fn is_prefix(bound: &[String], path: &[String]) -> bool {
    bound.len() <= path.len() && bound.iter().zip(path).all(|(a, b)| a == b)
}

/// A branch region of the output walk. Condition-level `if`s, statement-level `if`s and loop
/// calls create regions; everything else is straight-line within its region.
#[allow(clippy::struct_excessive_bools)] // each flag is a distinct path property
struct Region {
    parent: Option<usize>,
    /// A loop's base case — the branch of the loop body's own `if` that doesn't recurse —
    /// which executes exactly once, at the end, on every run of the loop. Its bindings are in
    /// the output on every path, so they cover uses anywhere in the loop body (see `must_of`).
    guaranteed_once: bool,
    /// The sibling group: regions sharing a group are the branches of one `if`, whose bindings
    /// are intersected.
    group: Option<usize>,
    /// The body of a compiler-generated `for` loop: its bindings re-execute for every
    /// iteration, which the unexamined-recursion check relies on (see `loop_covered`).
    loop_body: bool,
    /// The loop function whose body it is.
    loop_symbol: Option<SymbolId>,
    /// The body of a function that calls itself, set once the walk cuts the recursive call: like
    /// a loop's body, it's walked once but runs once for each call, so what one branch of an `if`
    /// in it builds can be output along with what the other one builds, by another call (see
    /// `unchecked_recreates`).
    recursive: bool,
    /// The region may not execute (a loop body, the branch of a statement-level `if`), so its
    /// bindings don't hold on every path through the parent.
    optional: bool,
    /// Every path through the region ends in a `raise`, so the spend fails and nothing built
    /// there is output: the region's bindings don't dilute intersections and its uses aren't
    /// reported.
    raising: bool,
    /// A callee's body root: the body is walked in a region of its own so its paths can be
    /// scoped for the from-cut exit check, and `must_of` reads through it so bindings
    /// attribute to the call site exactly as if the body had been walked in the caller's
    /// region directly.
    transparent: bool,
    /// The argument walk of a recursive cut: the callee may drop its arguments, so references
    /// found here prove only that the argument is evaluated, not that its value reaches the
    /// output — the from-cut exit check reads through them only for the argument of the very
    /// parameter being checked (see `every_path_refs`).
    cut_arg: bool,
    /// The callee parameter this argument walk maps to, when the region is a cut argument
    /// walk: a recursing path carries the checked parameter only through the argument for
    /// that same parameter.
    cut_arg_param: Option<SymbolId>,
}

/// The must-set of a region: the flows bound on every path through it — its own binding
/// entries, unioned with the intersection of each sibling branch group under it. Optional
/// regions (loop bodies, statement-`if` branches) and raising regions contribute nothing.
/// Whether a node's type is an atom, looking through references, aliases and single-member
/// unions. A pair whose first element is atom-typed is a condition written with its opcode
/// inline — a `(1, AggSigMe { .. })` item outputs as a Remark whose memo holds the signature,
/// which signs nothing — so its rest is arguments, data rather than conditions.
fn is_atom_typed(db: &Database, hir: HirId) -> bool {
    db.hir_type(hir).is_some_and(|ty| is_atom_type(db, ty))
}

/// The type of a node, or if none was recorded, such as for a field that's written as only its name
/// (`Pay { amount }`), the type of what it refers to.
pub(super) fn value_type(db: &Database, hir: HirId) -> Option<TypeId> {
    db.hir_type(hir).or_else(|| match db.hir(hir) {
        Hir::Reference(symbol) => match db.symbol(*symbol) {
            Symbol::Parameter(parameter) => Some(parameter.ty),
            Symbol::Binding(binding) => Some(binding.value.ty),
            Symbol::Constant(constant) => Some(constant.value.ty),
            _ => None,
        },
        _ => None,
    })
}

/// Whether a type is an atom (see `is_atom_typed`).
fn is_atom_type(db: &Database, mut id: TypeId) -> bool {
    let mut visited = HashSet::new();
    loop {
        if !visited.insert(id) {
            return false;
        }
        match db.ty(id) {
            Type::Ref(inner) => id = *inner,
            Type::Alias(alias) => id = alias.inner,
            Type::Union(ty) => {
                // A union whose every member is an atom — `Bool`, say — is still a single
                // atom on chain, so it can sit in an opcode slot.
                if ty.types.is_empty() {
                    return false;
                }
                for member in &ty.types {
                    let mut member_id = *member;
                    let mut seen = HashSet::new();
                    loop {
                        if !seen.insert(member_id) {
                            return false;
                        }
                        match db.ty(member_id) {
                            Type::Ref(inner) => member_id = *inner,
                            Type::Alias(alias) => member_id = alias.inner,
                            Type::Atom(_) => break,
                            _ => return false,
                        }
                    }
                }
                return true;
            }
            Type::Atom(_) => return true,
            _ => return false,
        }
    }
}

/// Whether a node's type is a list, looking through references, aliases and single-member
/// unions. List literals lower as cons chains — pairs whose type is a list — as often as as
/// `List` nodes, so item position is marked in the `Pair` arm as well (see `in_list_item`).
fn is_list_typed(db: &Database, hir: HirId) -> bool {
    // Structural: a pair whose rest is nil or another pair is a cons cell. List literals
    // lower as cons chains as often as as `List` nodes, and an explicit cons expression
    // types as `Pair` rather than `List`, so the type check alone misses them.
    if let Hir::Pair(_, rest) = db.hir(hir)
        && (matches!(db.hir(*rest), Hir::Nil | Hir::Pair(..))
            || is_list_node(db, *rest)
            || is_list_typed(db, *rest))
    {
        return true;
    }
    let Some(mut id) = db.hir_type(hir) else {
        return false;
    };
    let mut visited = HashSet::new();
    loop {
        if !visited.insert(id) {
            return false;
        }
        match db.ty(id) {
            Type::Ref(inner) => id = *inner,
            Type::Alias(alias) => id = alias.inner,
            Type::Union(ty) if ty.types.len() == 1 => id = ty.types[0],
            // A hand-written list type: `nil | (T, Rest)` — a union with a pair member and
            // no struct member (a union holding a struct is a sum type, not a list).
            Type::Union(ty) => {
                return ty.types.iter().any(|&m| matches!(db.ty(m), Type::Pair(_)))
                    && !ty.types.iter().any(|&m| is_struct(db, m));
            }
            // A generic struct, such as `Payment<Int>`, isn't one, whether it's named by the struct or
            // by a generic alias of it
            Type::Apply(apply) => return !is_generic_struct(db, apply.inner),
            _ => return false,
        }
    }
}

/// What a position in the output holds, derived from the entrypoint's return type and passed
/// down the walk. List position is a property of where a value is output, not of the node or of
/// its type: a cons cell may be typed as a pair, through a `let`, a non-empty list type or a
/// narrowed parameter, and a tuple of lists isn't a cons cell.
#[derive(Debug, PartialEq)]
enum Shape {
    /// The spine of a list: a pair's first element is an item, and its rest is the spine.
    List,
    /// A single item: read on chain as one condition, so a list or pair here is data.
    Item,
    /// Several shapes that disagree, or a type too deep to follow: nothing inside binds.
    Data,
    /// Several shapes that disagree, where one of them holds a list of conditions: nothing inside
    /// binds, as for `Data`, but conditions can be passed through it.
    Mixed,
    /// An atom, which holds no conditions: any other shape wins over it.
    Atom,
    /// The end of a list, which is an atom too.
    Nil,
    Pair(Rc<Shape>, Rc<Shape>),
    Struct(Slots),
    /// A union of a struct and a pair: which one it is depends on the node.
    Either(Rc<Shape>, Slots),
    /// Not known: nodes are classified by their own type instead (see `is_list_typed`).
    Unknown,
}

/// A struct's fields by where they're laid out and the name. The position among the fields isn't
/// enough, since the fields of a `tree struct` aren't in a list. A struct cast to another one only
/// matches the fields that are laid out the same.
type Slots = HashMap<(Vec<TypePath>, String), Rc<Shape>>;

/// How many cells of a tuple the shape follows. The spine doesn't branch, so it can be much
/// longer than `FIELDS_DEPTH`.
const SPINE_DEPTH: usize = 64;

/// The members of a type that aren't themselves unions. The type has already been substituted
/// (see `malleable_conditions`), so this only follows it: substituting again at every node copies
/// the whole type each time, which is gigabytes for a few mutually recursive structs.
fn shape_members(db: &Database, ty: TypeId, depth: usize, members: &mut Vec<TypeId>) {
    let mut current = ty;
    let mut visited = HashSet::new();
    loop {
        if !visited.insert(current) {
            members.push(current);
            return;
        }
        match db.ty(current) {
            Type::Ref(inner) => current = *inner,
            Type::Alias(alias) => current = alias.inner,
            Type::Union(union) if union.types.len() == 1 => current = union.types[0],
            Type::Union(union) if depth > 0 => {
                for &member in &union.types {
                    shape_members(db, member, depth - 1, members);
                }
                return;
            }
            _ => {
                members.push(current);
                return;
            }
        }
    }
}

/// The type of each field of an already substituted struct. Only a struct whose inner type is a
/// union on the way to a field needs new types for it.
fn shape_field_types(db: &mut Database, struct_: &rue_types::Struct) -> Vec<Option<TypeId>> {
    let shape = struct_.shape();
    let mut types = vec![None; struct_.fields.len()];
    let mut parts = vec![(&shape, struct_.inner)];
    while let Some((part, ty)) = parts.pop() {
        match part {
            FieldShape::Nil => {}
            FieldShape::Field(index) => types[*index] = Some(ty),
            FieldShape::Pair(first, rest) => {
                let mut members = Vec::new();
                shape_members(db, ty, FIELDS_DEPTH, &mut members);
                let [member] = members[..] else {
                    return rue_types::extract_field_types(db.types_mut(), struct_);
                };
                let Type::Pair(pair) = db.ty(member) else {
                    return rue_types::extract_field_types(db.types_mut(), struct_);
                };
                parts.push((rest, pair.rest));
                parts.push((first, pair.first));
            }
        }
    }
    types
}

/// Whether a type holds an enum variant, such as `Condition` or `Condition | (Int, Any)`.
fn holds_variant(db: &Database, ty: TypeId) -> bool {
    let mut members = Vec::new();
    shape_members(db, ty, FIELDS_DEPTH, &mut members);
    members.iter().any(|&member| {
        matches!(db.ty(member), Type::Struct(struct_) if struct_.fields.contains(DISCRIMINANT_FIELD))
    })
}

/// Whether an enum variant, or a type that can hide one, is anywhere inside a type.
fn reaches_variant(db: &Database, ty: TypeId) -> bool {
    let mut stack = vec![ty];
    let mut visited = HashSet::new();
    while let Some(ty) = stack.pop() {
        if !visited.insert(ty) {
            continue;
        }
        match db.ty(ty) {
            Type::Ref(inner) => stack.push(*inner),
            Type::Alias(alias) => stack.push(alias.inner),
            Type::Union(union) => stack.extend(union.types.iter().copied()),
            Type::Pair(pair) => stack.extend([pair.first, pair.rest]),
            Type::Struct(struct_) if struct_.fields.contains(DISCRIMINANT_FIELD) => return true,
            Type::Struct(struct_) => stack.push(struct_.inner),
            Type::Atom(_) | Type::Never => {}
            _ => return true,
        }
    }
    false
}

fn holds_list(shape: &Shape) -> bool {
    match shape {
        Shape::List => true,
        Shape::Item | Shape::Unknown | Shape::Data | Shape::Mixed | Shape::Atom | Shape::Nil => {
            false
        }
        Shape::Pair(first, rest) => holds_list(first) || holds_list(rest),
        Shape::Struct(fields) => fields.values().any(|field| holds_list(field)),
        Shape::Either(pair, fields) => {
            holds_list(pair) || fields.values().any(|field| holds_list(field))
        }
    }
}

/// Whether conditions can be output as a part of a value in the position: a list of them, a single
/// one, a list in only one of the readings of a union, or something that isn't known.
fn holds_conditions(shape: &Shape) -> bool {
    match shape {
        Shape::List | Shape::Item | Shape::Mixed | Shape::Unknown => true,
        Shape::Data | Shape::Atom | Shape::Nil => false,
        Shape::Pair(first, rest) => holds_conditions(first) || holds_conditions(rest),
        Shape::Struct(fields) => fields.values().any(|field| holds_conditions(field)),
        Shape::Either(pair, fields) => {
            holds_conditions(pair) || fields.values().any(|field| holds_conditions(field))
        }
    }
}

/// Where in a position there can be conditions, with the shape of each part that holds them.
fn condition_slots(
    shape: &Rc<Shape>,
    path: &mut Vec<TypePath>,
    slots: &mut Vec<(Vec<TypePath>, Rc<Shape>)>,
) {
    match &**shape {
        Shape::Pair(first, rest) => {
            for (step, part) in [(TypePath::First, first), (TypePath::Rest, rest)] {
                path.push(step);
                condition_slots(part, path, slots);
                path.pop();
            }
        }
        Shape::Struct(fields) => {
            let mut fields: Vec<_> = fields.iter().collect();
            fields.sort_unstable_by_key(|&(slot, _)| slot);
            for ((field, _), part) in fields {
                let length = path.len();
                path.extend(field);
                condition_slots(part, path, slots);
                path.truncate(length);
            }
        }
        _ if holds_conditions(shape) => slots.push((path.clone(), shape.clone())),
        _ => {}
    }
}

/// Whether a value of the type can be read as a condition written inline, whose opcode is an atom: a
/// pair or a struct whose first cell can be one.
fn may_open_with_atom(db: &Database, ty: TypeId) -> bool {
    let mut stack = vec![ty];
    let mut visited = HashSet::new();
    while let Some(ty) = stack.pop() {
        if !visited.insert(ty) {
            continue;
        }
        match db.ty(ty) {
            Type::Ref(inner) => stack.push(*inner),
            Type::Alias(alias) => stack.push(alias.inner),
            Type::Union(union) => stack.extend(union.types.iter().copied()),
            Type::Pair(pair) if may_be_atom(db, pair.first) => return true,
            Type::Struct(struct_) if !struct_.fields.contains(DISCRIMINANT_FIELD) => {
                stack.push(struct_.inner);
            }
            _ => {}
        }
    }
    false
}

/// Whether a value of the type can be read as a list, or the rest of one: its cells can end in nil,
/// which an `Int` or an `Any` can be too. A condition can't, since its opcode isn't an item.
fn may_be_spine(db: &Database, ty: TypeId) -> bool {
    let mut stack = vec![ty];
    let mut visited = HashSet::new();
    while let Some(ty) = stack.pop() {
        if !visited.insert(ty) {
            continue;
        }
        match db.ty(ty) {
            Type::Ref(inner) => stack.push(*inner),
            Type::Alias(alias) => stack.push(alias.inner),
            Type::Union(union) => stack.extend(union.types.iter().copied()),
            Type::Pair(pair) => stack.push(pair.rest),
            // A variant is an atom if none of the enum's variants have fields
            Type::Struct(struct_)
                if struct_.fields.contains(DISCRIMINANT_FIELD)
                    && !may_be_atom(db, struct_.inner) => {}
            Type::Struct(struct_) => stack.push(struct_.inner),
            Type::Atom(atom) => match &atom.restriction {
                Some(AtomRestriction::Value(value)) if !value.is_empty() => {}
                Some(AtomRestriction::Length(length)) if *length > 0 => {}
                _ => return true,
            },
            Type::Never => {}
            _ => return true,
        }
    }
    false
}

/// The shape of a position that may be either: where they disagree nothing binds, since a
/// spine isn't the stricter reading of an item, nor the other way around.
fn merge_shapes(a: &Rc<Shape>, b: &Rc<Shape>) -> Rc<Shape> {
    match (&**a, &**b) {
        _ if a == b => a.clone(),
        (Shape::Nil | Shape::Atom, Shape::Nil | Shape::Atom) => Rc::new(Shape::Atom),
        (Shape::Nil | Shape::Atom, _) => b.clone(),
        (_, Shape::Nil | Shape::Atom) => a.clone(),
        (Shape::Pair(a_first, a_rest), Shape::Pair(b_first, b_rest)) => Rc::new(Shape::Pair(
            merge_shapes(a_first, b_first),
            merge_shapes(a_rest, b_rest),
        )),
        (Shape::Mixed, _) | (_, Shape::Mixed) => Rc::new(Shape::Mixed),
        // An `Any` can be the condition too
        (Shape::Item, Shape::Unknown) | (Shape::Unknown, Shape::Item) => Rc::new(Shape::Mixed),
        _ if holds_list(a) || holds_list(b) => Rc::new(Shape::Mixed),
        _ => Rc::new(Shape::Data),
    }
}

/// How deep structs and the first elements of pairs are followed. The node cap and the
/// recursion cap bound the work.
const SHAPE_DEPTH: usize = 32;

/// How many type nodes `shape_of` visits before it gives up.
const SHAPE_NODE_CAP: usize = 4096;

/// How many times a struct is followed inside itself. Without a bound, a recursive struct with
/// several fields of its own type is exponential in the depth.
const SHAPE_RECURSION: usize = 2;

/// The fewest type nodes a field may visit, however many fields the others leave it.
const SHAPE_FIELD_NODES: usize = 64;

struct ShapeBudget {
    nodes: usize,
    /// How far `nodes` may go. Each field of a struct gets a share of what's left, so that a
    /// recursive type can't use up what the fields after it need.
    limit: usize,
    structs: Vec<TypeId>,
}

fn shape_of(
    db: &mut Database,
    ty: TypeId,
    depth: usize,
    spine: usize,
    budget: &mut ShapeBudget,
) -> Rc<Shape> {
    budget.nodes += 1;
    let mut members = Vec::new();
    shape_members(db, ty, FIELDS_DEPTH, &mut members);
    let single = members.len() == 1;
    let cut = depth == 0 || spine == 0 || budget.nodes > budget.limit;
    let mut atoms = !members.is_empty();
    let mut pair_shape: Option<Rc<Shape>> = None;
    let mut struct_shape: Option<Slots> = None;
    for member in members {
        match db.ty(member).clone() {
            Type::Atom(atom) => {
                if single
                    && matches!(&atom.restriction, Some(AtomRestriction::Value(value)) if value.is_empty())
                {
                    return Rc::new(Shape::Nil);
                }
            }
            Type::Pair(_) | Type::Struct(_) if cut => return Rc::new(Shape::Data),
            // Nested past what `shape_members` flattens
            Type::Union(_) => return Rc::new(Shape::Data),
            Type::Pair(pair) => {
                atoms = false;
                // In a union, a pair is a list's cell unless its rest is plainly not a list, or what
                // would be an item is a list of conditions
                let shape = if single
                    || !may_be_list(db, pair.rest)
                    || is_tuple_of_lists(db, member, false)
                {
                    // A condition's own fields are data, so a list among them isn't output
                    let rest = if holds_variant(db, pair.rest) && !may_be_list(db, pair.rest) {
                        Rc::new(Shape::Unknown)
                    } else {
                        shape_of(db, pair.rest, depth, spine - 1, budget)
                    };
                    let first = if holds_variant(db, pair.first) {
                        Rc::new(Shape::Item)
                    } else {
                        let first = shape_of(db, pair.first, depth - 1, SPINE_DEPTH, budget);
                        if may_be_spine(db, pair.rest)
                            && !holds_list(&first)
                            && !matches!(*first, Shape::Mixed | Shape::Atom | Shape::Nil)
                        {
                            Rc::new(Shape::Item)
                        } else {
                            first
                        }
                    };
                    Rc::new(Shape::Pair(first, rest))
                } else {
                    Rc::new(Shape::List)
                };
                pair_shape = Some(match pair_shape {
                    Some(other) => merge_shapes(&other, &shape),
                    None => shape,
                });
            }
            // A condition's fields are data, whatever they hold
            Type::Struct(struct_) if struct_.fields.contains(DISCRIMINANT_FIELD) => atoms = false,
            Type::Struct(struct_) => {
                atoms = false;
                let nested = budget
                    .structs
                    .iter()
                    .filter(|&&s| s == struct_.semantic)
                    .count();
                if nested >= SHAPE_RECURSION {
                    return Rc::new(Shape::Data);
                }
                budget.structs.push(struct_.semantic);
                let fields = struct_shape.get_or_insert_default();
                // Nothing inside can bind, and a recursive type such as a syntax tree would use
                // up the budget that the fields after it need
                if !reaches_variant(db, member) {
                    budget.structs.pop();
                    continue;
                }
                // The fields of a tree aren't its cells, so what they're in is classified first
                let tree = struct_
                    .layout
                    .is_tree()
                    .then(|| shape_of(db, struct_.inner, depth - 1, SPINE_DEPTH, budget));
                let types = shape_field_types(db, &struct_);
                let layout = struct_.shape();
                let last = struct_.fields.len();
                for (index, (name, ty)) in struct_.fields.iter().zip(types).enumerate() {
                    let Some(ty) = ty else { continue };
                    let spread = !struct_.nil_terminated && index + 1 == last;
                    let limit = budget.limit;
                    let share = limit.saturating_sub(budget.nodes) / (last - index);
                    budget.limit = limit.min(budget.nodes + share.max(SHAPE_FIELD_NODES));
                    let shape = if !spread && holds_variant(db, ty) {
                        Rc::new(Shape::Item)
                    } else {
                        let shape = shape_of(db, ty, depth - 1, SPINE_DEPTH, budget);
                        // A pair that opens with an atom is a condition written inline
                        if !spread
                            && !holds_list(&shape)
                            && !matches!(*shape, Shape::Mixed)
                            && may_open_with_atom(db, ty)
                            && reaches_variant(db, ty)
                        {
                            Rc::new(Shape::Item)
                        } else {
                            shape
                        }
                    };
                    budget.limit = limit;
                    let Some(path) = layout.path(index) else {
                        continue;
                    };
                    let shape = match &tree {
                        Some(tree) => part_shape(tree, &path),
                        None => shape,
                    };
                    let slot = (path, name.clone());
                    let shape = match fields.get(&slot) {
                        Some(other) => merge_shapes(other, &shape),
                        None => shape,
                    };
                    fields.insert(slot, shape);
                }
                budget.structs.pop();
            }
            _ => atoms = false,
        }
    }
    match (pair_shape, struct_shape) {
        (Some(pair), None) => pair,
        (None, Some(fields)) => Rc::new(Shape::Struct(fields)),
        (Some(pair), Some(fields)) => Rc::new(Shape::Either(pair, fields)),
        (None, None) if atoms => Rc::new(Shape::Atom),
        (None, None) => Rc::new(Shape::Unknown),
    }
}

/// The shape of what's at a path in a shape. What's inside of an item is data.
fn part_shape(shape: &Rc<Shape>, path: &[TypePath]) -> Rc<Shape> {
    let mut shape = shape.clone();
    for step in path {
        shape = match (&*shape, step) {
            (Shape::Pair(first, _), TypePath::First) => first.clone(),
            (Shape::Pair(_, rest), TypePath::Rest) => rest.clone(),
            (Shape::List, TypePath::First) => Rc::new(Shape::Item),
            (Shape::List | Shape::Unknown | Shape::Mixed, _) => shape,
            _ => return Rc::new(Shape::Data),
        };
    }
    shape
}

/// Whether the path is to an item of a list or to the rest of one, rather than to a part of an item.
fn is_cell(path: &[TypePath]) -> bool {
    path.split_last()
        .is_none_or(|(_, before)| before.iter().all(|&step| step == TypePath::Rest))
}

/// Whether a value of the type can be a struct, or isn't known not to be.
fn may_be_struct(db: &Database, ty: TypeId) -> bool {
    let mut members = Vec::new();
    shape_members(db, ty, FIELDS_DEPTH, &mut members);
    members
        .iter()
        .any(|&member| !matches!(db.ty(member), Type::Atom(_) | Type::Pair(_)))
}

/// Whether a value of the type can be the rest of a list: nil, a pair, or not known.
fn may_be_list(db: &Database, ty: TypeId) -> bool {
    let mut members = Vec::new();
    shape_members(db, ty, FIELDS_DEPTH, &mut members);
    members.iter().any(|&member| match db.ty(member) {
        Type::Atom(atom) => {
            matches!(&atom.restriction, Some(AtomRestriction::Value(value)) if value.is_empty())
        }
        Type::Struct(_) => false,
        _ => true,
    })
}

/// Whether a pair can only be a tuple although its rest can be a list, such as
/// `(Int, (List<Condition>, nil))`: a list of conditions is where a list would have an item. A
/// recursive type is a list of any length instead.
///
/// Something like `((Int, List<Condition>), nil)` can be a list too, whose first item is a condition
/// with the others in its arguments, where a signature doesn't bind. That's only a tuple if
/// `can_be_list` says that it doesn't matter.
fn is_tuple_of_lists(db: &Database, pair: TypeId, can_be_list: bool) -> bool {
    let mut found = false;
    // Whether everything so far can be an item
    let mut are_items = true;
    let mut current = pair;
    let mut visited = HashSet::new();
    while let Type::Pair(cell) = db.ty(current) {
        if !visited.insert(current) {
            return false;
        }
        if !holds_variant(db, cell.first) {
            let is_list = names_list(db, cell.first);
            let is_item = may_be_item(db, cell.first);
            if is_list && is_item && are_items && !can_be_list {
                return false;
            }
            found |= is_list;
            are_items &= is_item;
        }
        let mut members = Vec::new();
        shape_members(db, cell.rest, FIELDS_DEPTH, &mut members);
        // More than one way to go on is only followed for the spine of a list, which has one
        let mut cells = members
            .into_iter()
            .filter(|&member| matches!(db.ty(member), Type::Pair(_)));
        let Some(next) = cells.next() else {
            break;
        };
        current = next;
    }
    found
}

/// Whether a value of the type can be an item of a list of conditions: something that opens with an
/// atom, or whose type doesn't say what it is, such as an `Any`, which can be a condition too. An atom
/// can't be one, and neither can a list of conditions, whose first cell is a condition. A type that
/// holds a variant of an enum isn't asked about (see `is_tuple_of_lists`).
fn may_be_item(db: &Database, ty: TypeId) -> bool {
    let mut stack = vec![ty];
    let mut visited = HashSet::new();
    while let Some(ty) = stack.pop() {
        if !visited.insert(ty) {
            continue;
        }
        match db.ty(ty) {
            Type::Ref(inner) => stack.push(*inner),
            Type::Alias(alias) => stack.push(alias.inner),
            Type::Union(union) => stack.extend(union.types.iter().copied()),
            Type::Pair(pair) if may_be_atom(db, pair.first) => return true,
            Type::Struct(struct_) if !struct_.fields.contains(DISCRIMINANT_FIELD) => {
                stack.push(struct_.inner);
            }
            Type::Pair(_) | Type::Struct(_) | Type::Atom(_) | Type::Never => {}
            _ => return true,
        }
    }
    false
}

/// Whether a type says that there's a list of conditions in it, outside of a condition.
fn names_list(db: &Database, ty: TypeId) -> bool {
    let mut stack = vec![ty];
    let mut visited = HashSet::new();
    while let Some(ty) = stack.pop() {
        if !visited.insert(ty) {
            continue;
        }
        match db.ty(ty) {
            Type::Ref(inner) => stack.push(*inner),
            Type::Alias(alias) => stack.push(alias.inner),
            Type::Union(union) => stack.extend(union.types.iter().copied()),
            Type::Pair(pair) if holds_variant(db, pair.first) => return true,
            Type::Pair(pair) => stack.extend([pair.first, pair.rest]),
            Type::Struct(struct_) if !struct_.fields.contains(DISCRIMINANT_FIELD) => {
                stack.push(struct_.inner);
            }
            // The type of an expression isn't substituted
            Type::Apply(apply) => {
                if apply.generics.values().any(|&ty| holds_variant(db, ty)) {
                    return true;
                }
                stack.push(apply.inner);
                stack.extend(apply.generics.values().copied());
            }
            _ => {}
        }
    }
    false
}

/// Whether a node's type is a cons cell: a pair whose rest is nil, a list or another cons cell.
/// Only for positions whose shape isn't known, where it can match a tuple too (fail closed).
fn is_cons_typed(db: &Database, hir: HirId) -> bool {
    let mut ty = db.hir_type(hir);
    for _ in 0..FIELDS_DEPTH {
        let Some(id) = ty else { return false };
        match db.ty(id) {
            Type::Ref(inner) => ty = Some(*inner),
            Type::Alias(alias) => ty = Some(alias.inner),
            Type::Pair(pair) => match db.ty(pair.rest) {
                Type::Atom(_) => return true,
                _ => ty = Some(pair.rest),
            },
            Type::Apply(_) | Type::Union(_) => return true,
            _ => return false,
        }
    }
    false
}

/// Whether a node is an atom: a literal, or atom-typed (a constant or parameter of an atom
/// type — see `is_atom_typed`).
fn is_atom(db: &Database, hir: HirId) -> bool {
    matches!(
        db.hir(hir),
        Hir::Nil | Hir::Int(_) | Hir::Bytes(_) | Hir::String(_) | Hir::Bool(_)
    ) || is_atom_typed(db, hir)
}

/// The shape of the slot a field is laid out in: the field of that name, or for a struct cast to
/// one with other names, whatever the slot holds.
fn slot_shape(slots: &Slots, path: &[TypePath], name: &str) -> Rc<Shape> {
    if let Some(shape) = slots.get(&(path.to_vec(), name.to_string())) {
        return shape.clone();
    }
    slots
        .iter()
        .filter(|((slot, _), _)| slot[..] == *path)
        .map(|(_, shape)| shape.clone())
        .reduce(|a, b| merge_shapes(&a, &b))
        .unwrap_or_else(|| Rc::new(Shape::Data))
}

/// Where each field of a struct type is laid out.
pub(super) fn field_paths(db: &Database, ty: TypeId) -> HashMap<String, Vec<TypePath>> {
    let mut current = ty;
    for _ in 0..FIELDS_DEPTH {
        match db.ty(current) {
            Type::Ref(inner) => current = *inner,
            Type::Alias(alias) => current = alias.inner,
            Type::Apply(apply) => current = apply.inner,
            Type::Struct(struct_) => {
                let shape = struct_.shape();
                return struct_
                    .fields
                    .iter()
                    .enumerate()
                    .filter_map(|(index, name)| Some((name.clone(), shape.path(index)?)))
                    .collect();
            }
            _ => break,
        }
    }
    HashMap::new()
}

/// Whether a node is a list node, looking through references, bindings and constants — a
/// `let`-bound nested list is still a nested list when it appears as an item.
fn is_list_node(db: &Database, hir: HirId) -> bool {
    let mut hir = hir;
    for _ in 0..CALLEE_DEPTH {
        match db.hir(hir) {
            Hir::List(_) => return true,
            Hir::Reference(symbol) => match db.symbol(*symbol) {
                Symbol::Binding(binding) => hir = binding.value.hir,
                Symbol::Constant(constant) => hir = constant.value.hir,
                _ => return false,
            },
            Hir::Cast(inner) => hir = *inner,
            _ => return false,
        }
    }
    false
}

/// Whether a list item is a pair whose first element is an atom — a condition written with
/// its opcode inline, whose rest is arguments rather than conditions (see the `List` arm).
fn pair_opens_with_atom(db: &Database, hir: HirId) -> bool {
    match db.hir(hir) {
        Hir::Pair(first, _) => is_atom(db, *first),
        _ => false,
    }
}

fn must_of(
    region: usize,
    regions: &[Region],
    children: &[Vec<usize>],
    bound_entries: &[Vec<Flow>],
    must: &mut [Option<Flows>],
    guaranteed_source: Option<&[Option<Flows>]>,
) -> Flows {
    if let Some(cached) = &must[region] {
        return cached.clone();
    }
    let mut result: Flows = bound_entries[region].iter().cloned().collect();
    // Group sibling branch regions by their group id; intersect each group. Optional and
    // raising regions contribute nothing: they may not execute, or fail the spend.
    let mut groups: HashMap<usize, Vec<usize>> = HashMap::new();
    for &child in &children[region] {
        let child_region = &regions[child];
        if !child_region.optional
            && !child_region.raising
            && let Some(group) = child_region.group
        {
            groups.entry(group).or_default().push(child);
        }
    }
    let mut group_ids: Vec<usize> = groups.keys().copied().collect();
    group_ids.sort_unstable();
    for group in group_ids {
        let mut siblings = groups[&group].clone();
        siblings.sort_unstable();
        let mut intersection: Option<Flows> = None;
        for child in siblings {
            let child_must = must_of(
                child,
                regions,
                children,
                bound_entries,
                must,
                guaranteed_source,
            );
            intersection = Some(match intersection {
                None => child_must,
                Some(current) => current.intersection(&child_must).cloned().collect(),
            });
        }
        if let Some(intersection) = intersection {
            result.extend(intersection);
        }
    }
    // A transparent region (a callee's body root) stands in for the body having been walked
    // in this region directly: its must-set holds on every path through this region.
    for &child in &children[region] {
        if regions[child].transparent {
            result.extend(must_of(
                child,
                regions,
                children,
                bound_entries,
                must,
                guaranteed_source,
            ));
        }
    }
    // A loop's base case executes exactly once on every run, so its bindings hold on every path
    // through the loop body — add them directly rather than through the branch intersection.
    // The bindings added are read from `guaranteed_source` when it is given: a binding reached
    // through a parameter's argument walk proves only that the base case evaluates the
    // parameter, not that it outputs the call's argument — in a fold the parameter holds the
    // accumulated value, which an iterating branch may have discarded — so those bindings are
    // left out (see `Candidate::via_arg`).
    for &child in &children[region] {
        if regions[child].guaranteed_once {
            let child_must = match guaranteed_source {
                Some(source) => source[child].clone().unwrap_or_default(),
                None => must_of(
                    child,
                    regions,
                    children,
                    bound_entries,
                    must,
                    guaranteed_source,
                ),
            };
            result.extend(child_must);
        }
        // The base case is also reached when the list is empty, so what it binds holds outside of
        // the loop too: a signature after a spread loop covers what's before it. What it binds
        // through the loop's own parameter is only what's left of the list at the end.
        if regions[child].loop_body && !regions[child].raising {
            for &base in &children[child] {
                if !regions[base].guaranteed_once {
                    continue;
                }
                let base_must = match guaranteed_source {
                    Some(source) => source[base].clone().unwrap_or_default(),
                    None => must_of(
                        base,
                        regions,
                        children,
                        bound_entries,
                        must,
                        guaranteed_source,
                    ),
                };
                result.extend(base_must.into_iter().filter(|(_, _, roots)| {
                    roots
                        .iter()
                        .all(|&(symbol, _)| Some(symbol) != regions[child].loop_symbol)
                }));
            }
        }
    }
    must[region] = Some(result.clone());
    result
}

/// The must-set of a region over the from-cut bindings recorded in `entries`: the flows bound
/// on every path through the region. Mirrors `must_of` over the cut entries, with one
/// addition: an ungrouped child that isn't optional or raising is passed through on every path
/// (a nested cut's argument walk, a callee's transparent body, the continuation after a
/// control statement that can't return — may-return continuations are marked optional when
/// walked), so its must-set holds on every path through the parent.
fn cut_must_of(
    region: usize,
    regions: &[Region],
    children: &[Vec<usize>],
    entries: &[Vec<Flow>],
    must: &mut [Option<Flows>],
) -> Flows {
    if let Some(cached) = &must[region] {
        return cached.clone();
    }
    let mut result: Flows = entries[region].iter().cloned().collect();
    // Group sibling branch regions by their group id; intersect each group. Optional and
    // raising regions contribute nothing: they may not execute, or fail the spend. An
    // ungrouped child that isn't optional or raising is passed through on every path.
    let mut groups: HashMap<usize, Vec<usize>> = HashMap::new();
    for &child in &children[region] {
        let child_region = &regions[child];
        if child_region.optional || child_region.raising {
            continue;
        }
        match child_region.group {
            Some(group) => groups.entry(group).or_default().push(child),
            None => result.extend(cut_must_of(child, regions, children, entries, must)),
        }
    }
    let mut group_ids: Vec<usize> = groups.keys().copied().collect();
    group_ids.sort_unstable();
    for group in group_ids {
        let mut siblings = groups[&group].clone();
        siblings.sort_unstable();
        let mut intersection: Option<Flows> = None;
        for child in siblings {
            let child_must = cut_must_of(child, regions, children, entries, must);
            intersection = Some(match intersection {
                None => child_must,
                Some(current) => current.intersection(&child_must).cloned().collect(),
            });
        }
        if let Some(intersection) = intersection {
            result.extend(intersection);
        }
    }
    must[region] = Some(result.clone());
    result
}

/// Whether the region or any of its ancestors always raises.
fn region_raises(mut region: usize, regions: &[Region]) -> bool {
    loop {
        if regions[region].raising {
            return true;
        }
        match regions[region].parent {
            Some(parent) => region = parent,
            None => return false,
        }
    }
}

/// Whether the flow is bound on every path through the region, checking the region's must-set
/// and its ancestors'.
/// The binding information a coverage check reads: the region tree, the must-sets, and the
/// bindings found while walking recursive-call arguments, which cover cut findings only.
struct Coverage<'a> {
    regions: &'a [Region],
    must: &'a [Option<Flows>],
    cut_bindings: &'a [Vec<Flow>],
}

fn bound_at(
    mut region: usize,
    parameter: SymbolId,
    path: &[String],
    loop_root: &RootStack,
    coverage: &Coverage<'_>,
    for_cut: bool,
) -> bool {
    loop {
        let bound = coverage.must[region].as_ref().is_some_and(|flows| {
            flows
                .iter()
                .any(|(bound_parameter, bound_path, bound_root)| {
                    *bound_parameter == parameter
                        && loop_binding_covers(bound_path, bound_root, path, loop_root)
                })
        }) || (for_cut
            && coverage.cut_bindings[region].iter().any(
                |(bound_parameter, bound_path, bound_root)| {
                    *bound_parameter == parameter
                        && loop_binding_covers(bound_path, bound_root, path, loop_root)
                },
            ));
        if bound {
            return true;
        }
        match coverage.regions[region].parent {
            Some(parent) => region = parent,
            None => return false,
        }
    }
}

/// Whether a binding covers a use at every iteration depth of a loop. Both paths are as
/// recorded at depth 0. The cases:
/// - an empty binding path covers everything at every depth;
/// - binding and use share the loop root (same loop, same base path): they shift together
///   through the iterations, so the depth-0 prefix check holds at every depth;
/// - different roots: the `rest` segments insert at different positions, so only an empty
///   binding path (handled above) covers;
/// - a constant binding (no root) and a shifting use: the binding covers every depth only
///   when it is a prefix of the loop parameter's base path as well as of the use — signing
///   `sol.payouts` covers a loop over `sol.payouts`, but signing `payouts.first` does not
///   cover the loop's later iterations;
/// - a shifting binding and a constant use: the depth-0 execution's binding already covers
///   the use, and that signature is in the output;
/// - both constant: the plain prefix check.
fn loop_binding_covers(
    binding_path: &[String],
    binding_root: &RootStack,
    use_path: &[String],
    use_root: &RootStack,
) -> bool {
    if binding_path.is_empty() {
        return true;
    }
    // Same loops, same bases: binding and use shift together through the iterations, so the
    // depth-0 prefix check holds at every depth.
    if binding_root == use_root {
        return is_prefix(binding_path, use_path);
    }
    // The binding shifts with fewer loops than the use (its stack is a prefix of the use's):
    // at the extra inner depths the binding is constant, so it must contain the whole list
    // each extra loop iterates — signing the outer item covers its items at every outer depth.
    if !binding_root.is_empty() && use_root.starts_with(binding_root) {
        return is_prefix(binding_path, use_path)
            && use_root[binding_root.len()..]
                .iter()
                .all(|(_, base)| is_prefix(binding_path, base));
    }
    // A constant binding (empty stack) against a shifting use: it must contain the whole list
    // every loop in the use's stack iterates — signing `sol.payouts` covers a loop over
    // `sol.payouts`, but signing `payouts.first` covers only the first iteration.
    if binding_root.is_empty() && !use_root.is_empty() {
        return is_prefix(binding_path, use_path)
            && use_root
                .iter()
                .all(|(_, base)| is_prefix(binding_path, base));
    }
    // Everything else — the binding shifts with loops the use doesn't, or the stacks are
    // incomparable — fails closed: a conditional can skip the depth the binding was written
    // for while a later depth still emits the use.
    false
}

/// Whether a binding found while walking a recursive call's argument may cover the cut. The
/// signature must survive every enclosing cut's handling of the argument it flows through: at
/// each level the callee must forward the argument on its recursing path — the argument
/// evaluates to a value containing the parameter, on every path, so a fresh construction that
/// replaces the accumulator drops the signatures it carried — and output it on every exit
/// path, so a base case that drops the accumulator leaves the signature signing nothing. Loop
/// levels keep the induction rule (see `loop_covered`).
fn from_cut_binding_counts(
    candidate: &Candidate,
    referenced_params: &[HashSet<SymbolId>],
    regions: &[Region],
    children: &[Vec<usize>],
) -> bool {
    if candidate.cut_stack.is_empty() {
        return false;
    }
    for level in &candidate.cut_stack {
        let Some(parameter) = level.arg_param else {
            return false;
        };
        if level.is_loop {
            if !candidate.via_arg {
                return false;
            }
            let mut cursor = Some(candidate.region);
            let mut referenced = false;
            while let Some(id) = cursor {
                if referenced_params[id].contains(&parameter) {
                    referenced = true;
                    break;
                }
                if id == level.region {
                    break;
                }
                cursor = regions[id].parent;
            }
            if !referenced {
                return false;
            }
        } else {
            // The callee must output the parameter on every exit path. References inside a
            // recursive call's argument walk don't count (see `Region::cut_arg`): the callee
            // may drop the argument, so only that cut's own level checking its argument for
            // this parameter proves the value carries it.
            let Some(body_root) = level.body_root else {
                return false;
            };
            if !every_path_refs(
                regions,
                children,
                referenced_params,
                level.arg_region,
                parameter,
                None,
            ) {
                return false;
            }
            if !every_path_refs(
                regions,
                children,
                referenced_params,
                body_root,
                parameter,
                Some(level.region),
            ) {
                return false;
            }
        }
    }
    true
}

/// Whether `parameter` is referenced in output position on every path through the region
/// subtree rooted at `root`, skipping the subtree rooted at `skip` (the recursing path, which
/// the forwarding check covers). A region's own straight-line references hold on every path
/// through it; otherwise a single ungrouped child that guarantees the reference suffices
/// (every path passes through it), or a sibling group whose every branch guarantees it.
/// Recursive-cut argument walks (`Region::cut_arg`) are read through only for the argument
/// of the parameter being checked: the callee may drop an argument, so a reference inside an
/// argument for a different parameter proves only that it is evaluated.
fn every_path_refs(
    regions: &[Region],
    children: &[Vec<usize>],
    referenced_params: &[HashSet<SymbolId>],
    root: usize,
    parameter: SymbolId,
    skip: Option<usize>,
) -> bool {
    fn go(
        regions: &[Region],
        children: &[Vec<usize>],
        referenced_params: &[HashSet<SymbolId>],
        skipped: &HashSet<usize>,
        r: usize,
        parameter: SymbolId,
    ) -> bool {
        if skipped.contains(&r) || referenced_params[r].contains(&parameter) {
            return true;
        }
        let mut groups: HashMap<usize, Vec<usize>> = HashMap::new();
        for &c in &children[r] {
            if skipped.contains(&c) || regions[c].optional || regions[c].raising {
                continue;
            }
            // A recursive cut's argument walk is read through only for the argument of the
            // very parameter being checked: the callee may drop an argument, so a reference
            // inside an argument for a different parameter proves only that it is evaluated,
            // while a recursing path carries the parameter only through the argument for that
            // same parameter forwarding it.
            if regions[c].cut_arg && regions[c].cut_arg_param != Some(parameter) {
                continue;
            }
            match regions[c].group {
                Some(g) => groups.entry(g).or_default().push(c),
                None => {
                    if go(regions, children, referenced_params, skipped, c, parameter) {
                        return true;
                    }
                }
            }
        }
        groups.values().any(|siblings| {
            !siblings.is_empty()
                && siblings
                    .iter()
                    .all(|&s| go(regions, children, referenced_params, skipped, s, parameter))
        })
    }
    let mut skipped = HashSet::new();
    if let Some(skip) = skip {
        let mut stack = vec![skip];
        while let Some(id) = stack.pop() {
            if skipped.insert(id) {
                stack.extend(children[id].iter().copied());
            }
        }
    }
    go(
        regions,
        children,
        referenced_params,
        &skipped,
        root,
        parameter,
    )
}

/// Whether a recursive call cut in a compiler-generated loop is covered by induction. The loop
/// body re-executes for every iteration, so a use of the list's data that is bound within the
/// body is bound at every depth: the binding shifts by one `rest` per iteration, exactly as the
/// use does. Above the loop, only a binding of the whole parameter (an empty path) covers every
/// depth — a binding on part of the data covers only the iteration it was written for, which is
/// what the check exists to catch (a signature on the first payout does not cover the rest).
fn loop_covered(
    call: &Unexamined,
    root: usize,
    candidates: &[Candidate],
    roles: &[Option<Role>],
    regions: &[Region],
    must: &[Option<Flows>],
    cut_bindings: &[Vec<Flow>],
) -> bool {
    // Whether any use in the body carries this solution data at all. With none, there is
    // nothing the induction could cover — but the body may still use the data at deeper
    // iterations (the depth-0 item can be a constant), so that fails closed and reports.
    let mut matched = false;
    let covered = candidates.iter().enumerate().all(|(index, candidate)| {
        // Dropped candidates — deferred conditions, data inside non-condition structs, derived
        // signature messages — are uses the lint has already decided not to report, so they
        // don't block the induction either.
        if matches!(roles[index], Some(Role::Dropped)) {
            return true;
        }
        // Only uses inside the loop body, and only of the same solution data.
        let mut cursor = Some(candidate.region);
        let mut inside = false;
        while let Some(id) = cursor {
            if id == root {
                inside = true;
                break;
            }
            cursor = regions[id].parent;
        }
        if !inside {
            return true;
        }
        candidate.taint.iter().all(|entry| {
            // The candidate must carry the same data through the same loops: matching on the
            // parameter alone would let an unrelated field of the same struct (or a constant
            // depth-0 item) stand in for the cut entry's path.
            if entry.parameter != call.parameter || entry.loop_root != call.entry_root {
                return true;
            }
            matched = true;
            // Walk the whole ancestor chain: bindings inside the body shift with the
            // iterations when they share the use's loop root, and bindings above the loop
            // cover every depth only through the base-path rule in `loop_binding_covers`.
            let mut cursor = Some(candidate.region);
            while let Some(id) = cursor {
                let bound = must[id].as_ref().is_some_and(|flows| {
                    flows.iter().any(|(parameter, path, root)| {
                        *parameter == entry.parameter
                            && loop_binding_covers(path, root, &entry.path, &entry.loop_root)
                    })
                }) || cut_bindings[id].iter().any(|(parameter, path, root)| {
                    *parameter == entry.parameter
                        && loop_binding_covers(path, root, &entry.path, &entry.loop_root)
                });
                if bound {
                    return true;
                }
                cursor = regions[id].parent;
            }
            false
        })
    });
    matched && covered
}

/// The malleable conditions of an entrypoint: the fields of the output conditions that data from
/// the entrypoint's unmarked parameters reaches, without a signature covering the data or an
/// assertion pinning it to the coin. `function` must be a function that's built as an
/// entrypoint, such as a file's `main` or an export; anything else returns no findings.
pub fn malleable_conditions(db: &mut Database, function: SymbolId) -> Vec<MalleableCondition> {
    solution_flows(db, function).malleable
}

/// The malleable conditions and the conditions passed through of an entrypoint, from one walk
/// over its body, so the two lints that report them share the analysis. `function` must be a
/// function that's built as an entrypoint, such as a file's `main` or an export; anything else
/// returns no findings.
pub fn solution_flows(db: &mut Database, function: SymbolId) -> SolutionFlows {
    let entrypoint = function;
    let Symbol::Function(symbol) = db.symbol(function) else {
        return SolutionFlows::default();
    };
    if symbol.kind == FunctionKind::External {
        return SolutionFlows::default();
    }
    let function = symbol.clone();

    let sources = solution_parameters(db, &function);
    let curried: HashSet<SymbolId> = function
        .parameters
        .iter()
        .copied()
        .filter(|parameter| !sources.contains(parameter))
        .collect();

    let (elements, elements_overflow) = condition_elements(db, function.return_type);
    // With no condition element in the return type, no candidate can classify as a condition
    // and no unexamined call is reported, so the analysis would find nothing: skip the walk.
    // An overflowed walk fails closed instead: every struct is treated as a condition.
    if elements.is_empty() && !elements_overflow {
        return SolutionFlows::default();
    }

    let return_type = rue_types::substitute(db.types_mut(), function.return_type);
    let shape = shape_of(
        db,
        return_type,
        SHAPE_DEPTH,
        SPINE_DEPTH,
        &mut ShapeBudget {
            nodes: 0,
            limit: SHAPE_NODE_CAP,
            structs: Vec::new(),
        },
    );

    // The walk only reads the database, so it holds it immutably; the classification below needs
    // it mutably, and runs once the walk is done.
    let mut walker = Walker {
        db,
        entrypoint,
        curried: &curried,
        asserted: Vec::new(),
        shape,
        sources: &sources,
        visiting: HashSet::new(),
        unrolling: HashSet::new(),
        rewalking: HashSet::new(),
        loop_fields: Vec::new(),
        field_regions: HashMap::new(),
        cut_field: None,
        projections: Vec::new(),
        positions: Vec::new(),
        loop_reads: Vec::new(),
        sites: Vec::new(),
        casts: HashSet::new(),
        read_as: Vec::new(),
        same_types: HashMap::new(),
        hides_condition: HashMap::new(),
        opaque: HashMap::new(),
        elements: &elements,
        in_cast: false,
        casts_lost: false,
        positions_of: RefCell::new(HashMap::new()),
        regions: vec![Region {
            parent: None,
            group: None,
            loop_body: false,
            loop_symbol: None,
            recursive: false,
            guaranteed_once: false,
            optional: false,
            raising: false,
            transparent: false,
            cut_arg: false,
            cut_arg_param: None,
        }],
        candidates: Vec::new(),
        enclosing: Vec::new(),
        unexamined: Vec::new(),
        last_srcloc: None,
        cut_fired: HashSet::new(),
        in_cut_args: false,
        in_unseen_args: false,
        in_const: false,
        writes_struct: HashMap::new(),
        in_built_args: false,
        reaching: HashMap::new(),
        outputs: HashMap::new(),
        loop_bodies: Vec::new(),
        in_arg_walk: false,
        cut_stack: Vec::new(),
        body_stack: Vec::new(),
        referenced_params: vec![HashSet::new()],
        in_binding_value: false,
        cut_conditional: false,
        in_list_item: false,
        memo: HashMap::new(),
        frames: HashMap::new(),
        identities: HashMap::new(),
        identity_reads: HashSet::new(),
        captured: HashMap::new(),
        call_bodies: Vec::new(),
        built: HashMap::new(),
        built_cut: 0,
        building: Vec::new(),
        cut_loops: HashSet::new(),
        next_frame_id: 0,
        steps: 0,
        budget_exceeded: false,
        passed: Vec::new(),
        projecting: 0,
        via: Vec::new(),
        whole_refs: HashMap::new(),
        unresolved: false,
        field_base: 0,
        reach_steps: 0,
        reach_via: Vec::new(),
        reach_functions: Vec::new(),
        reach_trusted: false,
        reach_hidden: None,
    };
    // The entrypoint's body is one that a call can run again, like any other function's (see
    // `Walker::exit_loop`)
    walker.enter_loop(entrypoint, 0, None);
    walker.walk_output(function.body, &Vec::new(), 0, true);
    walker.exit_loop(entrypoint);
    let Walker {
        asserted,
        regions,
        candidates,
        passed,
        whole_refs,
        unexamined,
        referenced_params,
        casts,
        casts_lost,
        positions_of,
        budget_exceeded,
        ..
    } = walker;
    let positions_of = positions_of.into_inner();

    // The children of each region, precomputed so must_of doesn't scan every region per call.
    let mut children: Vec<Vec<usize>> = vec![Vec::new(); regions.len()];
    for (child, region) in regions.iter().enumerate() {
        if let Some(parent) = region.parent {
            children[parent].push(child);
        }
    }

    // Classify each candidate's struct, grouped by struct so an `AggSig*`'s key can be checked
    // before its message is trusted. A variant of the element type is a condition; anything else
    // (a `Morph` holding conditions, a `Memos` inside a `CreateCoin`) isn't, and its candidates
    // are dropped — the structure walk already looked inside it for conditions of its own.
    let mut by_struct: HashMap<HirId, Vec<usize>> = HashMap::new();
    for (index, candidate) in candidates.iter().enumerate() {
        by_struct.entry(candidate.hir).or_default().push(index);
    }
    // Classify each struct once, in deterministic order (by first candidate index).
    let mut structs: Vec<(HirId, Vec<usize>)> = by_struct.into_iter().collect();
    structs.sort_by_key(|(_, indices)| indices[0]);

    let mut cache: HashMap<HirId, Option<Classified>> = HashMap::new();
    let (cast_conditions, cast_parts, cast_tuples) = cast_conditions(db, casts, &elements);
    let in_casts: HashSet<HirId> = candidates
        .iter()
        .filter(|candidate| candidate.in_cast || casts_lost)
        .map(|candidate| candidate.hir)
        .collect();
    let mut cast_types: HashMap<HirId, Option<TypeId>> = HashMap::new();
    let mut cast_type = |db: &mut Database, hir: HirId| {
        *cast_types
            .entry(hir)
            .or_insert_with(|| classify(db, hir).map(|(_, ty)| ty))
    };
    let mut roles: Vec<Option<Role>> = vec![None; candidates.len()];
    let mut variant_by_struct: HashMap<HirId, String> = HashMap::new();
    let mut bound_entries: Vec<Vec<Flow>> = vec![Vec::new(); regions.len()];
    // The same bindings without the ones reached through a parameter's argument walk: a
    // parameter in a loop's base case holds the accumulated value, not the call's argument,
    // so those bindings cannot prove the base case outputs them (see `must_of`).
    let mut bound_entries_noarg: Vec<Vec<Flow>> = vec![Vec::new(); regions.len()];
    // Bindings found while walking a recursive call's arguments: they cover the cut finding
    // itself only, never ordinary uses (see `Candidate::from_cut`).
    let mut cut_bindings: Vec<Vec<Flow>> = vec![Vec::new(); regions.len()];
    // The same bindings recorded per region while classifying, and the cut levels they were
    // found at: extended into `cut_bindings` once every candidate is classified, filtered to
    // the flows that hold on every path through each level's argument walk (see `cut_must_of`).
    let mut cut_entries: Vec<Vec<Flow>> = vec![Vec::new(); regions.len()];
    let mut cut_levels: Vec<CutLevel> = Vec::new();
    for (hir, indices) in structs {
        let Some(classified) = classify_struct(db, hir, &elements, elements_overflow, &mut cache)
        else {
            continue;
        };
        variant_by_struct.insert(hir, classified.variant.clone());
        let opcode = classified.opcode;
        if !classified.is_condition {
            // A struct that isn't a variant of the element type is still read as a condition if
            // it's cast to one
            let ty = cast_type(db, hir);
            let is_condition = ty.is_some_and(|ty| cast_conditions.contains(&ty));
            let is_part = ty.is_some_and(|ty| cast_parts.contains(&ty));
            for &index in &indices {
                // Inside of a condition's fields it's data, which the condition is reported for
                let is_data = candidates[index].enclosing.iter().any(|&(enclosing, _)| {
                    classify_struct(db, enclosing, &elements, elements_overflow, &mut cache)
                        .is_some_and(|classified| classified.is_condition)
                });
                // So is what's inside of a struct that's cast to one, or that's a part of one, as
                // long as that struct is reported
                let is_cast = is_condition
                    || is_part
                        && !candidates[index].enclosing.iter().any(|&(enclosing, _)| {
                            in_casts.contains(&enclosing)
                                && cast_type(db, enclosing).is_some_and(|ty| {
                                    cast_conditions.contains(&ty) || cast_parts.contains(&ty)
                                })
                        });
                let in_cast = candidates[index].in_cast || casts_lost;
                roles[index] = Some(if is_cast && in_cast && !is_data {
                    Role::Use
                } else {
                    Role::Dropped
                });
            }
        } else if opcode.is_some_and(|op| DEFERRED_OPCODES.contains(&op)) {
            for &index in &indices {
                roles[index] = Some(Role::Dropped);
            }
        } else if opcode.is_some_and(|op| PIN_OPCODES.contains(&op)) {
            // Pinning: structural flows into the field that's laid out in the slot the opcode
            // reads on chain are bound to the coin's actual property. Any other field,
            // and a spread, which can put solution data in that slot, binds nothing. A
            // non-structural flow pins only the derived value, which can only fail the spend
            // when changed — dropped, not reported.
            let pin_field = classified.field_at(&FIRST_ARGUMENT);
            for &index in &indices {
                let candidate = &candidates[index];
                // A spread field splices its value into the output: only its first element
                // lands in the pin slot, so the whole value pins nothing.
                if Some(candidate.field.as_str()) != pin_field {
                    roles[index] = Some(Role::Use);
                    continue;
                }
                let structural: Flows = candidate
                    .taint
                    .iter()
                    .filter(|entry| entry.structural)
                    .map(|entry| (entry.parameter, entry.path.clone(), entry.loop_root.clone()))
                    .collect();
                if structural.is_empty() {
                    roles[index] = Some(Role::Dropped);
                } else if binding_allowed(db, candidate, &elements, elements_overflow, &mut cache) {
                    if candidate.from_cut {
                        if from_cut_binding_counts(
                            candidate,
                            &referenced_params,
                            &regions,
                            &children,
                        ) {
                            cut_entries[candidate.region].extend(structural.iter().cloned());
                            cut_levels.extend(candidate.cut_stack.iter().cloned());
                        }
                    } else {
                        if !candidate.via_arg {
                            bound_entries_noarg[candidate.region]
                                .extend(structural.iter().cloned());
                        }
                        bound_entries[candidate.region].extend(structural);
                    }
                    roles[index] = Some(Role::Bound);
                } else {
                    // Not in true output position, so it binds nothing — but its flows still
                    // reach output data and are reported.
                    roles[index] = Some(Role::Use);
                }
            }
        } else if opcode.is_some_and(|op| AGGSIG_OPCODES.contains(&op)) {
            // A signature binds only when its key is trusted: no solution data and nothing
            // unknown in the key slot — the field that's laid out where the opcode reads the
            // public key on chain, whatever it's named, or that the slot is a part of — or the
            // spread, and not `AggSigUnsafe`, which commits to no coin data. The message is the
            // field that's laid out in the slot after it.
            let key_field = classified.field_at(&FIRST_ARGUMENT);
            let message_field = classified.field_at(&SECOND_ARGUMENT);
            let key_tainted = indices.iter().any(|&index| {
                let candidate = &candidates[index];
                (classified.holds(&candidate.field, &FIRST_ARGUMENT)
                    || candidate.field == "(spread)")
                    && (!candidate.taint.is_empty() || candidate.unknown)
            });
            let signs = key_field.is_some() && !key_tainted && opcode != Some(AGGSIG_UNSAFE);
            for &index in &indices {
                let candidate = &candidates[index];
                if Some(candidate.field.as_str()) == message_field && signs {
                    let structural: Flows = candidate
                        .taint
                        .iter()
                        .filter(|entry| entry.structural)
                        .map(|entry| (entry.parameter, entry.path.clone(), entry.loop_root.clone()))
                        .collect();
                    if structural.is_empty() {
                        // The signature covers a derived value; changing the inputs can leave it
                        // the same, so nothing is bound — but the message itself can only fail
                        // the spend when changed under a trusted key.
                        roles[index] = Some(Role::Dropped);
                    } else if binding_allowed(
                        db,
                        candidate,
                        &elements,
                        elements_overflow,
                        &mut cache,
                    ) {
                        if candidate.from_cut {
                            if from_cut_binding_counts(
                                candidate,
                                &referenced_params,
                                &regions,
                                &children,
                            ) {
                                cut_entries[candidate.region].extend(structural.iter().cloned());
                                cut_levels.extend(candidate.cut_stack.iter().cloned());
                            }
                        } else {
                            if !candidate.via_arg {
                                bound_entries_noarg[candidate.region]
                                    .extend(structural.iter().cloned());
                            }
                            bound_entries[candidate.region].extend(structural);
                        }
                        roles[index] = Some(Role::Bound);
                    } else {
                        roles[index] = Some(Role::Use);
                    }
                } else {
                    roles[index] = Some(Role::Use);
                }
            }
        } else {
            for &index in &indices {
                roles[index] = Some(Role::Use);
            }
        }
    }

    // A from-cut binding covers its cut only when the signature holds on every path through
    // the cut's argument walk: a signature added on one branch of an `if` in the argument, in
    // a helper that returns early without signing, or in a loop body that may not execute
    // signs nothing on the paths that skip it.
    let mut cut_must: Vec<Option<Flows>> = vec![None; regions.len()];
    for level in &cut_levels {
        let flows = cut_must_of(
            level.arg_region,
            &regions,
            &children,
            &cut_entries,
            &mut cut_must,
        );
        cut_bindings[level.region].extend(flows.iter().cloned());
    }

    // Two must-set passes: one without the via-argument bindings, which the guaranteed-once
    // extension of the full pass reads (see `must_of`), and the full pass itself, which every
    // coverage check reads.
    let mut must_noarg: Vec<Option<Flows>> = vec![None; regions.len()];
    for region in 0..regions.len() {
        must_of(
            region,
            &regions,
            &children,
            &bound_entries_noarg,
            &mut must_noarg,
            None,
        );
    }
    let mut must: Vec<Option<Flows>> = vec![None; regions.len()];
    for region in 0..regions.len() {
        must_of(
            region,
            &regions,
            &children,
            &bound_entries,
            &mut must,
            Some(&must_noarg),
        );
    }

    let coverage = Coverage {
        regions: &regions,
        must: &must,
        cut_bindings: &cut_bindings,
    };
    // Collect the uses, dropping those bound on every path and those in regions that always
    // raise (the spend fails, so nothing there is output).
    let mut findings: Vec<Finding> = Vec::new();
    for (index, candidate) in candidates.iter().enumerate() {
        if !matches!(roles[index], Some(Role::Use))
            || candidate.from_cut
            || region_raises(candidate.region, &regions)
        {
            continue;
        }
        for entry in &candidate.taint {
            if !bound_at(
                candidate.region,
                entry.parameter,
                &entry.path,
                &entry.loop_root,
                &coverage,
                false,
            ) {
                findings.push(Finding {
                    parameter: entry.parameter,
                    path: shown_path(&entry.path),
                    condition: variant_by_struct
                        .get(&candidate.hir)
                        .cloned()
                        .unwrap_or_default(),
                    field: candidate.field.clone(),
                    hir: candidate.hir,
                    field_hir: candidate.field_hir,
                    srcloc: None,
                    fallback_srcloc: candidate.fallback_srcloc.clone(),
                });
            }
        }
    }
    // The step budget ran out: report every solution parameter loudly, since its flows may not
    // have been fully examined.
    if budget_exceeded {
        for &parameter in &sources {
            findings.push(Finding {
                parameter,
                path: Vec::new(),
                condition: "(analysis)".to_string(),
                field: "(budget exceeded)".to_string(),
                hir: function.body,
                field_hir: function.body,
                srcloc: None,
                fallback_srcloc: None,
            });
        }
    }
    // Solution data passed to a recursive call whose deeper iterations aren't examined. Only
    // when the entrypoint returns conditions at all: otherwise nothing reaches an output
    // condition.
    if !elements.is_empty() || elements_overflow {
        for call in &unexamined {
            if region_raises(call.region, &regions) {
                continue;
            }
            let covered = match call.loop_root {
                Some(root) => loop_covered(
                    call,
                    root,
                    &candidates,
                    &roles,
                    &regions,
                    &must,
                    &cut_bindings,
                ),
                None => bound_at(
                    call.region,
                    call.parameter,
                    &call.path,
                    &call.entry_root,
                    &coverage,
                    true,
                ),
            };
            if covered {
                continue;
            }
            // The message differs for a call this analysis cannot see into (an if-selected or
            // computed callee) versus a recursion cut.
            let field = if call.callee == "(a call this analysis cannot see into)" {
                "(opaque call)"
            } else {
                "(recursive call)"
            };
            findings.push(Finding {
                parameter: call.parameter,
                path: shown_path(&call.path),
                condition: call.callee.clone(),
                field: field.to_string(),
                hir: call.hir,
                field_hir: call.hir,
                srcloc: call.srcloc.clone(),
                fallback_srcloc: None,
            });
        }
    }
    findings.retain(|finding| !finding.condition.is_empty());

    let unbound = unbound_announcements(
        db,
        &asserted,
        &elements,
        elements_overflow,
        &mut cache,
        &regions,
        &coverage,
        function.body,
    );
    let (recreate, recreations, lineage, must_amount) = unchecked_recreates(
        db,
        &asserted,
        &elements,
        elements_overflow,
        &mut cache,
        &regions,
        &children,
        &positions_of,
        entrypoint,
        function.body,
    );

    // Classify each value recorded as passed through to the output whole (see `Passed`): drop
    // the ones in regions that always raise, the ones inside a struct that classifies as a
    // condition (their fields are data, which the malleable findings cover), and the ones whose
    // type holds no condition and isn't cast to one; then apply each source family's rule.
    let references = reachable_references(db, function.body);
    let looked_at = |pass: &Passed| {
        pass.via.iter().any(|symbol| {
            let all = references.get(symbol).map_or(0, HashSet::len);
            let whole = whole_refs.get(symbol).map_or(0, HashSet::len);
            all > whole
        })
    };
    let mut passthrough: Vec<(PassthroughSource, bool, HirId, Option<SrcLoc>)> = Vec::new();
    for pass in &passed {
        if region_raises(pass.region, &regions) {
            continue;
        }
        let is_data = pass.enclosing.iter().any(|&(enclosing, _)| {
            classify_struct(db, enclosing, &elements, elements_overflow, &mut cache)
                .is_some_and(|classified| classified.is_condition)
        });
        if is_data {
            continue;
        }
        // A value whose type holds no condition is one if a struct or a tuple in it is cast to one
        if !pass.typed {
            let cast = (pass.in_cast || casts_lost)
                && pass.ty.is_some_and(|ty| {
                    let ty = rue_types::substitute(db.types_mut(), ty);
                    structs_in(db, ty).iter().any(|struct_| {
                        cast_conditions.contains(struct_) || cast_parts.contains(struct_)
                    }) || holds_tuple(db, ty, &cast_tuples)
                });
            if !cast {
                continue;
            }
        }
        match &pass.source {
            PassedSource::Solution => {
                let mut entries: Vec<&Entry> = pass.taint.iter().collect();
                entries.sort_by_key(|entry| (entry.parameter.index(), entry.path.clone()));
                for entry in entries {
                    if !bound_at(
                        pass.region,
                        entry.parameter,
                        &entry.path,
                        &entry.loop_root,
                        &coverage,
                        false,
                    ) {
                        passthrough.push((
                            PassthroughSource::Solution {
                                parameter: entry.parameter,
                                path: shown_path(&entry.path),
                            },
                            pass.item,
                            pass.hir,
                            pass.srcloc.clone(),
                        ));
                    }
                }
            }
            PassedSource::Call(CalleeRoot::Parameter(parameter)) => {
                if sources.contains(parameter) {
                    if !bound_at(pass.region, *parameter, &[], &Vec::new(), &coverage, false) {
                        passthrough.push((
                            PassthroughSource::SolutionPuzzle {
                                parameter: *parameter,
                                path: Vec::new(),
                            },
                            pass.item,
                            pass.hir,
                            pass.srcloc.clone(),
                        ));
                    }
                } else if !looked_at(pass) {
                    passthrough.push((
                        PassthroughSource::InnerPuzzle {
                            parameter: *parameter,
                        },
                        pass.item,
                        pass.hir,
                        pass.srcloc.clone(),
                    ));
                }
            }
            PassedSource::Call(CalleeRoot::External(_)) if looked_at(pass) => {}
            PassedSource::Call(CalleeRoot::External(function)) => {
                passthrough.push((
                    PassthroughSource::External {
                        function: *function,
                    },
                    pass.item,
                    pass.hir,
                    pass.srcloc.clone(),
                ));
            }
            PassedSource::Call(CalleeRoot::Computed) => {
                // The callee's own solution data, if it's a pure projection of the solution
                let mut entries: Vec<&Entry> =
                    pass.taint.iter().filter(|entry| entry.structural).collect();
                entries.sort_by_key(|entry| (entry.parameter.index(), entry.path.clone()));
                if entries.is_empty() && !looked_at(pass) {
                    passthrough.push((
                        PassthroughSource::Computed,
                        pass.item,
                        pass.hir,
                        pass.srcloc.clone(),
                    ));
                }
                for entry in entries {
                    if !bound_at(
                        pass.region,
                        entry.parameter,
                        &entry.path,
                        &entry.loop_root,
                        &coverage,
                        false,
                    ) {
                        passthrough.push((
                            PassthroughSource::SolutionPuzzle {
                                parameter: entry.parameter,
                                path: shown_path(&entry.path),
                            },
                            pass.item,
                            pass.hir,
                            pass.srcloc.clone(),
                        ));
                    }
                }
            }
        }
    }
    let mut seen_pass = HashSet::new();
    let mut passthrough: Vec<PassthroughCondition> = passthrough
        .into_iter()
        .filter_map(|(source, item, hir, srcloc)| {
            let own = db.hir_srcloc(hir).cloned();
            let srcloc = match own {
                Some(srcloc) if matches!(srcloc.source.kind, SourceKind::File(_)) => Some(srcloc),
                own => srcloc
                    .or(own)
                    .or_else(|| db.hir_srcloc(function.body).cloned()),
            }?;
            if !seen_pass.insert((
                format!("{:?}", srcloc.source.kind),
                srcloc.span.start,
                source.clone(),
                item,
            )) {
                return None;
            }
            Some(PassthroughCondition {
                source,
                item,
                srcloc,
            })
        })
        .collect();
    // Reported in source order, so the diagnostics don't depend on hash iteration order: by
    // location, then by source variant in declaration order, then by parameter and path.
    let variant_order = |source: &PassthroughSource| match source {
        PassthroughSource::Solution { .. } => 0,
        PassthroughSource::SolutionPuzzle { .. } => 1,
        PassthroughSource::InnerPuzzle { .. } => 2,
        PassthroughSource::External { .. } => 3,
        PassthroughSource::Computed => 4,
    };
    let source_key = |source: &PassthroughSource| match source {
        PassthroughSource::Solution { parameter, path }
        | PassthroughSource::SolutionPuzzle { parameter, path } => {
            (parameter.index(), path.clone())
        }
        PassthroughSource::InnerPuzzle { parameter } => (parameter.index(), Vec::new()),
        PassthroughSource::External { function } => (function.index(), Vec::new()),
        PassthroughSource::Computed => (usize::MAX, Vec::new()),
    };
    passthrough.sort_by_key(|finding| {
        (
            format!("{:?}", finding.srcloc.source.kind),
            finding.srcloc.span.start,
            variant_order(&finding.source),
            source_key(&finding.source),
            finding.item,
        )
    });

    // One finding per condition site, parameter and field, keeping the shortest path (then the
    // lexicographically smallest, so the choice doesn't depend on hash iteration order), reported
    // in source order so the diagnostics don't depend on hash iteration order.
    let mut shortest: HashMap<(HirId, SymbolId, String), Finding> = HashMap::new();
    for finding in findings {
        let key = (finding.hir, finding.parameter, finding.field.clone());
        match shortest.get(&key) {
            Some(existing)
                if (existing.path.len(), &existing.path) <= (finding.path.len(), &finding.path) =>
            {
                // Keep the existing one
            }
            _ => {
                shortest.insert(key, finding);
            }
        }
    }
    let mut findings: Vec<Finding> = shortest.into_values().collect();
    findings.sort_by_key(|finding| {
        (
            db.hir_srcloc(finding.hir)
                .map(|srcloc| (format!("{:?}", srcloc.source.kind), srcloc.span.start))
                .unwrap_or_default(),
            finding.parameter.index(),
            finding.field.clone(),
            finding.path.clone(),
        )
    });

    let malleable = findings
        .into_iter()
        .filter_map(|finding| {
            // The finding's own node when it's user code; otherwise the user-code call site
            // remembered where it was found (a struct built inside the standard library, or a
            // synthesized recursive call, has no user location of its own), then the field's
            // node, then the standard-library location — better than dropping the finding.
            let own = db.hir_srcloc(finding.hir).cloned();
            let srcloc = match own {
                Some(srcloc) if matches!(srcloc.source.kind, SourceKind::File(_)) => Some(srcloc),
                own => finding
                    .fallback_srcloc
                    .clone()
                    .or_else(|| finding.srcloc.clone())
                    .or(own)
                    .or_else(|| db.hir_srcloc(finding.field_hir).cloned())
                    // A finding is never dropped for want of a location
                    .or_else(|| db.hir_srcloc(function.body).cloned()),
            }?;
            Some(MalleableCondition {
                parameter: finding.parameter,
                // The tail of a struct that's updated isn't a field, so the struct is reported
                path: finding
                    .path
                    .into_iter()
                    .take_while(|name| !name.starts_with('{'))
                    .collect(),
                condition: finding.condition,
                field: finding.field,
                srcloc,
            })
        })
        .collect();
    let (parity, parity_budget_exceeded) =
        singleton_parities(db, entrypoint, &recreations, lineage, budget_exceeded);
    let fee = unsigned_fees(
        db,
        &asserted,
        &elements,
        elements_overflow,
        &mut cache,
        &regions,
        &children,
        &must_amount,
        &curried,
        entrypoint,
        function.body,
    );
    // A walk that stopped early may not have reached a signature that the function builds
    let fee_budget_exceeded = budget_exceeded && builds_amount_blind_signature(db, function.body);
    SolutionFlows {
        fee,
        fee_budget_exceeded,
        parity,
        parity_budget_exceeded,
        recreate,
        unbound,
        malleable,
        passthrough,
        budget_exceeded,
    }
}

/// The assertions about other spends that aren't bound, from the first arguments recorded for
/// every struct in output position (see `Asserted`). A part is built from the solution alone when
/// it carries solution data that's unbound where the condition is, none that's bound, and nothing
/// from a `#[curried]` parameter.
#[allow(clippy::too_many_arguments)]
fn unbound_announcements(
    db: &mut Database,
    asserted: &[Asserted],
    elements: &[TypeId],
    elements_overflow: bool,
    cache: &mut HashMap<HirId, Option<Classified>>,
    regions: &[Region],
    coverage: &Coverage<'_>,
    body: HirId,
) -> Vec<UnboundAnnouncement> {
    let mut unbound: Vec<UnboundAnnouncement> = Vec::new();
    let mut seen = HashSet::new();
    for record in asserted {
        if record.synthetic {
            continue;
        }
        let Some(classified) = classify_struct(db, record.hir, elements, elements_overflow, cache)
        else {
            continue;
        };
        let Some(opcode) = classified.opcode else {
            continue;
        };
        let is_announcement = ANNOUNCEMENT_ASSERTIONS.contains(&opcode);
        if !classified.is_condition
            || !(is_announcement || CONCURRENT_ASSERTIONS.contains(&opcode))
            || region_raises(record.region, regions)
        {
            continue;
        }
        // The field that's laid out where the opcode reads its first argument, or that the slot
        // is a part of, or a spread, which can put anything there
        let is_slot = classified.field_at(&FIRST_ARGUMENT) == Some(record.field.as_str());
        if !is_slot
            && !classified.holds(&record.field, &FIRST_ARGUMENT)
            && record.field != "(spread)"
        {
            continue;
        }
        // Inside of another condition's fields, or of a struct that's an item of the list
        // without being a condition, it's data
        let is_data = record.enclosing.iter().any(|&(enclosing, item)| {
            classify_struct(db, enclosing, elements, elements_overflow, cache)
                .is_some_and(|classified| classified.is_condition || (item && !record.given))
        });
        if is_data {
            continue;
        }
        let chosen = |part: &Part| -> Option<Vec<(SymbolId, Vec<String>)>> {
            // Path-separated alternatives: a part is reported when ANY path holds solution
            // data with no anchor on that path. Within one alternative (one path), an anchor
            // binds the whole alternative — that's the accepted "one anchor binds the whole
            // part" rule. Across alternatives (different paths), a bound value on one path
            // doesn't silence an unbound one on another. When there are no alternatives (the
            // value isn't one of several depending on the path), the merged taint is checked
            // as a single alternative.
            let single;
            let alternatives: &[Alternative] = if part.alternatives.is_empty() {
                single = Alternative {
                    taint: part.taint.clone(),
                    curried: part.curried,
                    ..Alternative::default()
                };
                std::slice::from_ref(&single)
            } else {
                &part.alternatives
            };
            let mut flows = Vec::new();
            let mut any_unbound = false;
            for alt in alternatives {
                if alt.curried {
                    continue;
                }
                let mut alt_flows = Vec::new();
                let mut has_anchor = false;
                for entry in &alt.taint {
                    if bound_at(
                        record.region,
                        entry.parameter,
                        &entry.path,
                        &entry.loop_root,
                        coverage,
                        false,
                    ) {
                        has_anchor = true;
                        continue;
                    }
                    // The tail of a struct that's updated isn't a field, so the struct is named
                    let path: Vec<String> = shown_path(&entry.path)
                        .into_iter()
                        .take_while(|name| !name.starts_with('{'))
                        .collect();
                    alt_flows.push((entry.parameter, path));
                }
                // An anchor anywhere in this path binds the whole path (accepted limit); only
                // a path with solution data and no anchor is reported.
                if !has_anchor && !alt_flows.is_empty() {
                    any_unbound = true;
                    flows.extend(alt_flows);
                }
            }
            if !any_unbound {
                return None;
            }
            flows.sort_by_key(|(parameter, path)| (parameter.index(), path.clone()));
            flows.dedup();
            (!flows.is_empty()).then_some(flows)
        };
        let (part, flows) = if !is_announcement {
            let Some(flows) = chosen(&record.whole) else {
                continue;
            };
            (UnboundPart::Spend, flows)
        } else if let (true, Some([announcer, message])) = (is_slot, &record.parts) {
            match (chosen(announcer), chosen(message)) {
                (Some(mut flows), Some(message)) => {
                    flows.extend(message);
                    flows.sort_by_key(|(parameter, path)| (parameter.index(), path.clone()));
                    flows.dedup();
                    (UnboundPart::Id, flows)
                }
                (Some(flows), None) => (UnboundPart::Announcer, flows),
                (None, Some(flows)) => (UnboundPart::Message, flows),
                (None, None) => continue,
            }
        } else {
            let Some(flows) = chosen(&record.whole) else {
                continue;
            };
            (UnboundPart::Id, flows)
        };
        let own = db.hir_srcloc(record.hir).cloned();
        let srcloc = match own {
            Some(srcloc) if matches!(srcloc.source.kind, SourceKind::File(_)) => Some(srcloc),
            own => record
                .fallback_srcloc
                .clone()
                .or(own)
                .or_else(|| db.hir_srcloc(body).cloned()),
        };
        let Some(srcloc) = srcloc else {
            continue;
        };
        if !seen.insert((
            format!("{:?}", srcloc.source.kind),
            srcloc.span.start,
            part,
            flows.clone(),
        )) {
            continue;
        }
        unbound.push(UnboundAnnouncement {
            condition: classified.variant.clone(),
            opcode,
            part,
            flows,
            srcloc,
        });
    }
    // Reported in source order, so the diagnostics don't depend on hash iteration order
    unbound.sort_by_key(|finding| {
        (
            format!("{:?}", finding.srcloc.source.kind),
            finding.srcloc.span.start,
            finding.part,
            finding
                .flows
                .iter()
                .map(|(parameter, path)| (parameter.index(), path.clone()))
                .collect::<Vec<_>>(),
        )
    });
    unbound
}

/// The `CreateCoin` conditions that recreate the coin without the coin's own amount being
/// asserted, from the fields recorded for every struct in output position (see `Asserted`).
///
/// Every value is judged path by path (`Asserted::paths`), since what one branch of an `if`
/// gives it says nothing about the other.
///
/// A `CreateCoin` recreates the coin when, on some path, its puzzle hash is a value from the
/// solution that an assertion that can be output along with it pins to the coin's own puzzle hash
/// (`RecreateKind::Pinned`), or is computed from a `#[curried]` value (`RecreateKind::Computed`).
/// It's reported when, on some path, its amount is built from the solution, isn't all what a call
/// that can't be seen into returned, and isn't tied to the amount that the coin holds: no
/// `AssertMyAmount`, and no `AssertMyCoinId` whose id is built with `coinid` on every path, that's
/// output on every path that outputs it asserts a value that the amount is built from, whichever
/// path the asserted value takes, or the very value that the amount is built from on every path
/// of its own. An asserted amount that the puzzle knows without the solution ties what's built
/// from a `#[curried]` value. A signature doesn't count: whoever signs can claim an amount that
/// the coin doesn't hold.
#[allow(clippy::too_many_arguments)]
fn unchecked_recreates(
    db: &mut Database,
    asserted: &[Asserted],
    elements: &[TypeId],
    elements_overflow: bool,
    cache: &mut HashMap<HirId, Option<Classified>>,
    regions: &[Region],
    children: &[Vec<usize>],
    positions_of: &HashMap<SymbolId, HashMap<Vec<String>, Option<Vec<TypePath>>>>,
    entrypoint: SymbolId,
    body: HirId,
) -> (
    Vec<UncheckedRecreate>,
    Vec<Recreation>,
    bool,
    Vec<Option<Flows>>,
) {
    // Inside of another condition's fields, or of a struct that's an item of the list without
    // being a condition, it's data
    let mut classified_of: HashMap<HirId, Option<Classified>> = HashMap::new();
    for record in asserted {
        classified_of
            .entry(record.hir)
            .or_insert_with(|| classify_struct(db, record.hir, elements, elements_overflow, cache));
    }
    let data: Vec<bool> = asserted
        .iter()
        .map(|record| {
            record.enclosing.iter().any(|&(enclosing, item)| {
                classify_struct(db, enclosing, elements, elements_overflow, cache)
                    .is_some_and(|classified| classified.is_condition || (item && !record.given))
            })
        })
        .collect();
    // The record of what's laid out where the opcode reads an argument: the field in exactly the
    // slot, or the part of a spread field that's there
    let is_argument = |classified: &Classified, record: &Asserted, index: usize| {
        let slot: &[TypePath] = if index == 0 {
            &FIRST_ARGUMENT
        } else {
            &SECOND_ARGUMENT
        };
        match classified.field_at(slot) {
            Some(name) => record.field == name,
            None => record.field == ARGUMENT_INSIDE[index],
        }
    };

    // An assertion that isn't about a value from the solution (`AssertMyAmount { amount: 1 }`)
    // counts too, so it's a flow of its own: the entrypoint with a path that no parameter has.
    let asserts_amount: Flow = own_amount_flow(entrypoint);
    let flow_of =
        |entry: &Entry| -> Flow { (entry.parameter, entry.path.clone(), entry.loop_root.clone()) };
    // An assertion also asserts the value itself, whatever it's built from (see
    // `Walker::identity`): a flow of its own, like the one above.
    let same_value = |identity: u64| -> Flow { same_value_flow(entrypoint, identity) };
    // Whether the puzzle is told the value on some path, by the solution or by what's curried,
    // rather than computing it from constants alone. A constant is the same value wherever it's
    // used, named or not, so an amount that's built from one isn't thereby built from what the
    // coin holds: `AssertMyAmount { amount: ONE }` says nothing about `claimed + ONE`.
    let told = |paths: &[Alternative]| {
        paths
            .iter()
            .any(|path| !path.taint.is_empty() || path.curried || path.reads_curried)
    };
    // What an asserted amount holds whichever path it takes: a value that only one branch of an
    // `if` asserts isn't checked on the other. A path with no solution data is an amount that the
    // puzzle knows there, and one that's all what a call that can't be seen into returned asserts
    // nothing that's recognized. A part of what another path holds is on both.
    let common = |paths: &[Alternative]| -> Vec<Flow> {
        let held: Vec<Vec<Flow>> = paths
            .iter()
            .map(|path| {
                // Nor does the solution data that the value isn't known to hold: that of a
                // value whose parts aren't told apart names all of them, and what a recursive
                // call returns is one of what it's given (see `Value::inexact`)
                if path.chosen_elsewhere() {
                    Vec::new()
                } else if path.taint.is_empty() {
                    vec![asserts_amount.clone()]
                } else {
                    let held = path.taint.iter().filter(|entry| !path.is_inexact(entry));
                    held.map(flow_of).collect()
                }
            })
            .collect();
        let mut common: Vec<Flow> = Vec::new();
        for flow in held.iter().flatten() {
            let on_every_path = held.iter().all(|flows| {
                flows.iter().any(|(parameter, path, root)| {
                    *parameter == flow.0 && *root == flow.2 && is_prefix(path, &flow.1)
                })
            });
            if on_every_path && !common.contains(flow) {
                common.push(flow.clone());
            }
        }
        common
    };

    // The value from the solution that an asserted amount is, as it is, whichever path it takes:
    // a flow of its own for each, for `singleton_parity`, which asks whether the amount that the
    // coin holds is odd. What the amount is only built from says nothing about that. Which value
    // it is, is said by where it's laid out in the parameter and not by the names of the fields
    // that lead there, which another layout gives to other parts of it: a value that's read as
    // `Swapped` has its `amount` where a `Claim` has its `nonce`.
    let mut exact_roots: Vec<OwnAmount> = Vec::new();
    let mut exact_flow = |paths: &[Alternative]| -> Option<Flow> {
        let mut root: Option<OwnAmount> = None;
        for path in paths {
            if !path.pure || path.chosen_elsewhere() || path.taint.len() != 1 {
                return None;
            }
            let entry = path.taint.iter().next()?;
            if !entry.loop_root.is_empty() || path.is_inexact(entry) {
                return None;
            }
            let position = if entry.path.is_empty() {
                Some(Vec::new())
            } else {
                positions_of
                    .get(&entry.parameter)
                    .and_then(|noted| noted.get(&entry.path))
                    .cloned()
                    .flatten()
            };
            let found = OwnAmount {
                parameter: entry.parameter,
                path: shown_path(&entry.path),
                position,
            };
            if root.as_ref().is_some_and(|root| *root != found) {
                return None;
            }
            root = Some(found);
        }
        let root = root?;
        let index = exact_roots
            .iter()
            .position(|known| *known == root)
            .unwrap_or_else(|| {
                exact_roots.push(root);
                exact_roots.len() - 1
            });
        Some((
            entrypoint,
            vec!["(exact amount)".to_string(), index.to_string()],
            Vec::new(),
        ))
    };
    // The assertion itself is a flow too, also for `singleton_parity`: the walks of a recreation
    // are told apart by which assertions each of them outputs.
    let mut assertions: Vec<HirId> = Vec::new();
    let assertion_flow = |index: usize| -> Flow {
        (
            entrypoint,
            vec!["(assertion)".to_string(), index.to_string()],
            Vec::new(),
        )
    };
    // Whether the puzzle checks where its coin comes from: an `AssertMyParentId`, or the parent
    // of the `coinid` that an `AssertMyCoinId` asserts, that's built from a `#[curried]` value.
    let mut lineage = false;

    // What asserts the coin's own amount in each region, and the values that are pinned to its
    // own puzzle hash, with the region that pins them.
    let mut amount_entries: Vec<Vec<Flow>> = vec![Vec::new(); regions.len()];
    let mut amount_noarg: Vec<Vec<Flow>> = vec![Vec::new(); regions.len()];
    let mut pins: Vec<(usize, Flow)> = Vec::new();
    for (index, record) in asserted.iter().enumerate() {
        let Some(classified) = &classified_of[&record.hir] else {
            continue;
        };
        let Some(opcode) = classified.opcode else {
            continue;
        };
        // Only what's laid out where the opcode reads what's asserted, and not what's data
        // inside of another condition or of an item that isn't one
        if !classified.is_condition
            || !is_argument(classified, record, 0)
            || data[index]
            || region_raises(record.region, regions)
        {
            continue;
        }
        // The id of a coin that's built with `coinid` holds the puzzle's own hash whether or not
        // the puzzle checks its parent, so there it's the parent that counts
        let origin = match (opcode, &record.coin) {
            (ASSERT_MY_COIN_ID, Some(coin)) => Some(&coin.parent),
            (ASSERT_MY_COIN_ID | ASSERT_MY_PARENT_ID, _) => Some(&record.paths),
            _ => None,
        };
        if origin.is_some_and(|paths| paths.iter().any(|path| path.curried || path.reads_curried)) {
            lineage = true;
        }
        let exact = match opcode {
            ASSERT_MY_AMOUNT => exact_flow(&record.paths),
            ASSERT_MY_COIN_ID => record
                .coin
                .as_ref()
                .and_then(|coin| exact_flow(&coin.amount)),
            _ => None,
        };
        // An amount that comes from somewhere the analysis can't see, with no solution data that
        // it could be told by, says nothing: it isn't one that the puzzle knows by itself
        // The value that's asserted is the amount that the coin holds, even then: what's built
        // from that very value is tied to it.
        let (amount, puzzle, identity): (Option<Vec<Flow>>, Vec<Flow>, Option<u64>) = match opcode {
            ASSERT_MY_AMOUNT if record.unknown && record.whole.taint.is_empty() => (
                None,
                Vec::new(),
                record.identity.filter(|_| told(&record.paths)),
            ),
            ASSERT_MY_AMOUNT => (
                Some(common(&record.paths)),
                Vec::new(),
                record.identity.filter(|_| told(&record.paths)),
            ),
            ASSERT_MY_PUZZLE_HASH => (
                None,
                record
                    .paths
                    .iter()
                    .filter(|path| path.pure && path.taint.len() == 1)
                    .flat_map(|path| path.taint.iter().map(flow_of))
                    .collect(),
                None,
            ),
            ASSERT_MY_COIN_ID => match &record.coin {
                Some(coin) => (
                    (!(coin.unknown_amount
                        && coin.amount.iter().all(|path| path.taint.is_empty())))
                    .then(|| common(&coin.amount)),
                    coin.puzzle
                        .iter()
                        .flat_map(|path| path.taint.iter().map(flow_of))
                        .collect(),
                    coin.amount_identity.filter(|_| told(&coin.amount)),
                ),
                None => continue,
            },
            _ => continue,
        };
        let mut amount = amount.unwrap_or_default();
        amount.extend(identity.map(same_value));
        amount.extend(exact);
        if !amount.is_empty() {
            let index = assertions
                .iter()
                .position(|known| *known == record.hir)
                .unwrap_or_else(|| {
                    assertions.push(record.hir);
                    assertions.len() - 1
                });
            amount.push(assertion_flow(index));
        }
        // What a fold may drop doesn't tie the amount of a coin that it keeps, and neither does
        // what's passed to a recursive call, which may not output it, nor what's only walked
        // for what it uses, which isn't in true output position (as for the pins of the
        // malleable findings, see `binding_allowed`): a struct that a field is read from where
        // the walk can't tell which, or what's given to a call that it can't see into. Any of
        // them may be output, though, so what it pins is still a puzzle hash that can be the
        // coin's own.
        if !record.kept || record.from_cut || !record.structure {
            amount.clear();
        }
        if !amount.is_empty() {
            if !record.via_arg {
                amount_noarg[record.region].extend(amount.iter().cloned());
            }
            amount_entries[record.region].extend(amount);
        }
        pins.extend(puzzle.into_iter().map(|flow| (record.region, flow)));
    }
    let mut must_noarg: Vec<Option<Flows>> = vec![None; regions.len()];
    for region in 0..regions.len() {
        must_of(
            region,
            regions,
            children,
            &amount_noarg,
            &mut must_noarg,
            None,
        );
    }
    let mut must_amount: Vec<Option<Flows>> = vec![None; regions.len()];
    for region in 0..regions.len() {
        must_of(
            region,
            regions,
            children,
            &amount_entries,
            &mut must_amount,
            Some(&must_noarg),
        );
    }
    // Whether exactly the flow is in the must-set of the region or of one around it
    let holds = |mut region: usize, flow: &Flow| loop {
        if must_amount[region]
            .as_ref()
            .is_some_and(|flows| flows.contains(flow))
        {
            return true;
        }
        match regions[region].parent {
            Some(parent) => region = parent,
            None => return false,
        }
    };
    // Whether two regions are different branches of one `if`, or inside of them, so nothing
    // that's built in one is output along with what's built in the other. That's only so if the
    // `if` runs once: in the body of a loop, or of a function that calls itself, one iteration
    // can take one branch and another the other, and a spend outputs what both build.
    let exclusive = |a: usize, b: usize| {
        let mut chain = vec![a];
        while let Some(parent) = regions[chain[chain.len() - 1]].parent {
            chain.push(parent);
        }
        let mut below = None;
        let mut region = b;
        loop {
            if let Some(position) = chain.iter().position(|&ancestor| ancestor == region) {
                let repeats = chain[position..]
                    .iter()
                    .any(|&around| regions[around].loop_body || regions[around].recursive);
                if repeats {
                    return false;
                }
                return match (position.checked_sub(1).map(|index| chain[index]), below) {
                    (Some(a), Some(b)) => {
                        let (a, b): (&Region, &Region) = (&regions[a], &regions[b]);
                        a.group.is_some() && a.group == b.group
                    }
                    _ => false,
                };
            }
            below = Some(region);
            match regions[region].parent {
                Some(parent) => region = parent,
                None => return false,
            }
        }
    };
    let no_cut_bindings: Vec<Vec<Flow>> = vec![Vec::new(); regions.len()];
    let amount_coverage = Coverage {
        regions,
        must: &must_amount,
        cut_bindings: &no_cut_bindings,
    };

    // The records of each walk of a struct
    let mut instances: Vec<(usize, Vec<usize>)> = Vec::new();
    let mut instance_index: HashMap<usize, usize> = HashMap::new();
    for (index, record) in asserted.iter().enumerate() {
        let slot = *instance_index.entry(record.instance).or_insert_with(|| {
            instances.push((record.instance, Vec::new()));
            instances.len() - 1
        });
        instances[slot].1.push(index);
    }

    let mut recreate: Vec<UncheckedRecreate> = Vec::new();
    let mut recreations: Vec<Recreation> = Vec::new();
    let mut seen = HashSet::new();
    for (_, indices) in instances {
        let first = &asserted[indices[0]];
        let Some(classified) = &classified_of[&first.hir] else {
            continue;
        };
        if !classified.is_condition
            || classified.opcode != Some(CREATE_COIN)
            || data[indices[0]]
            || region_raises(first.region, regions)
        {
            continue;
        }
        let argument = |index: usize| {
            indices
                .iter()
                .map(|&record| &asserted[record])
                .find(|record| is_argument(classified, record, index))
        };
        let spread = indices
            .iter()
            .map(|&index| &asserted[index])
            .find(|record| record.field == "(spread)");
        let Some(puzzle) = argument(0) else {
            continue;
        };
        // An amount that isn't written, and isn't a field of what the struct is updated from, is
        // somewhere in that
        let Some(amount) = argument(1).or(spread) else {
            continue;
        };
        // A curried puzzle hash as it is, or what a curried function returns for one, is a
        // destination; what's computed from a curried value is the puzzle's own hash. One path
        // that's the coin's own is enough: `if close { destination } else { own }` recreates it.
        let mut kind = None;
        for path in &puzzle.paths {
            let own = path.pure
                && path.taint.len() == 1
                && path.taint.iter().all(|entry| {
                    let flow = flow_of(entry);
                    pins.iter()
                        .any(|(region, pin)| *pin == flow && !exclusive(*region, first.region))
                });
            if own {
                kind = Some(RecreateKind::Pinned);
                break;
            }
            if (path.curried || path.reads_curried) && path.computed && !path.bare && !path.vouched
            {
                kind = Some(RecreateKind::Computed);
            }
        }
        let Some(kind) = kind else {
            continue;
        };
        let fixed = amount.whole.taint.is_empty();
        let known = holds(first.region, &asserts_amount);
        // The amount is built from the very value that's asserted, on every path that it takes
        let same = amount
            .built_from
            .iter()
            .any(|&identity| holds(first.region, &same_value(identity)));
        // Path-separated alternatives, as for the assertions about other spends: an amount that's
        // built from the asserted one on one path doesn't cover what it's built from on another.
        // A path with no solution data is an amount that the puzzle fixes there. One that's all
        // what a call that can't be seen into returned, such as the amount of a coin that an
        // inner puzzle creates, is the callee's to choose: a layer that wraps the coins of its
        // inner puzzle has no say in it. And when the puzzle knows what the coin holds without
        // the solution, what it builds from a curried value is tied to that.
        let mut untied: Taint = Taint::new();
        for path in &amount.paths {
            if path.chosen_elsewhere() {
                continue;
            }
            let tied = (known && path.curried)
                || path.taint.iter().any(|entry| {
                    bound_at(
                        first.region,
                        entry.parameter,
                        &entry.path,
                        &entry.loop_root,
                        &amount_coverage,
                        false,
                    )
                });
            if !tied {
                untied.extend(path.taint.iter().cloned());
            }
        }
        let mut flows: Vec<(SymbolId, Vec<String>)> = untied
            .iter()
            .map(|entry| {
                // The tail of a struct that's updated isn't a field, so the struct is named
                let path: Vec<String> = shown_path(&entry.path)
                    .into_iter()
                    .take_while(|name| !name.starts_with('{'))
                    .collect();
                (entry.parameter, path)
            })
            .collect();
        flows.sort_by_key(|(parameter, path)| (parameter.index(), path.clone()));
        flows.dedup();
        let own_srcloc = db.hir_srcloc(first.hir).cloned();
        let srcloc = match own_srcloc {
            Some(srcloc) if matches!(srcloc.source.kind, SourceKind::File(_)) => Some(srcloc),
            own_srcloc => first
                .fallback_srcloc
                .clone()
                .or(own_srcloc)
                .or_else(|| db.hir_srcloc(body).cloned()),
        };
        let Some(srcloc) = srcloc else {
            continue;
        };
        // Every recreation is one for `singleton_parity`, whatever its amount is. One that's
        // walked more than once, such as through a helper that's called twice, keeps what's
        // asserted on every walk.
        let own_amounts: Vec<OwnAmount> = exact_roots
            .iter()
            .enumerate()
            .filter(|(index, _)| {
                let flow: Flow = (
                    entrypoint,
                    vec!["(exact amount)".to_string(), index.to_string()],
                    Vec::new(),
                );
                holds(first.region, &flow)
            })
            .map(|(_, root)| root.clone())
            .collect();
        let wraps = amount.paths.iter().any(Alternative::chosen_elsewhere);
        let walk = RecreationWalk {
            own_amounts,
            known_amount: known,
            assertions: assertions
                .iter()
                .enumerate()
                .filter(|(index, _)| holds(first.region, &assertion_flow(*index)))
                .map(|(_, hir)| *hir)
                .collect(),
        };
        match recreations.iter_mut().find(|other| other.hir == first.hir) {
            Some(other) => {
                if other.walks.len() >= WALK_CAP {
                    let (merged, rest) = other.walks.split_at_mut(1);
                    for walk in rest.iter().chain([&walk]) {
                        merged[0].merge(walk);
                    }
                    other.walks.truncate(1);
                } else if !other.walks.contains(&walk) {
                    other.walks.push(walk);
                }
                other.wraps |= wraps;
                other.kind = other.kind.max(kind);
            }
            None => recreations.push(Recreation {
                hir: first.hir,
                condition: classified.variant.clone(),
                kind,
                srcloc: srcloc.clone(),
                walks: vec![walk],
                wraps,
            }),
        }
        if fixed || same || untied.is_empty() {
            continue;
        }
        if !seen.insert((
            format!("{:?}", srcloc.source.kind),
            srcloc.span.start,
            kind,
            flows.clone(),
        )) {
            continue;
        }
        recreate.push(UncheckedRecreate {
            condition: classified.variant.clone(),
            kind,
            flows,
            srcloc,
        });
    }
    // Reported in source order, so the diagnostics don't depend on hash iteration order
    recreate.sort_by_key(|finding| {
        (
            format!("{:?}", finding.srcloc.source.kind),
            finding.srcloc.span.start,
            finding.kind,
            finding
                .flows
                .iter()
                .map(|(parameter, path)| (parameter.index(), path.clone()))
                .collect::<Vec<_>>(),
        )
    });
    (recreate, recreations, lineage, must_amount)
}

/// The flow of an assertion of the coin's amount that holds no solution data: the entrypoint
/// with a path that no parameter has (see `unchecked_recreates`).
fn own_amount_flow(entrypoint: SymbolId) -> Flow {
    (entrypoint, vec!["(own amount)".to_string()], Vec::new())
}

/// The flow of the very value that an assertion of the coin's amount asserts (see
/// `Walker::identity`).
fn same_value_flow(entrypoint: SymbolId, identity: u64) -> Flow {
    (
        entrypoint,
        vec!["(same value)".to_string(), format!("{identity:016x}")],
        Vec::new(),
    )
}

/// The node that says what the coin holds in what an `AssertMyCoinId` asserts: the amount of a
/// `coinid` that the value is written as, through bindings, constants and casts, or else the
/// value itself.
fn written_amount(db: &Database, value: HirId) -> HirId {
    let mut hir = value;
    for _ in 0..CALLEE_DEPTH {
        match db.hir(hir) {
            Hir::Reference(symbol) => match db.symbol(*symbol) {
                Symbol::Binding(binding) => hir = binding.value.hir,
                Symbol::Constant(constant) => hir = constant.value.hir,
                _ => return value,
            },
            Hir::Cast(inner) => hir = *inner,
            Hir::Const(expression) => hir = expression.value,
            Hir::CoinId(_, _, amount) => return *amount,
            _ => return value,
        }
    }
    value
}

/// The atom that a node is written as, through bindings, constants, casts and const expressions:
/// what the chain sees of a literal, so `0`, `nil` and `false` are the same one.
fn written_atom(db: &Database, value: HirId) -> Option<Vec<u8>> {
    let mut hir = value;
    for _ in 0..CALLEE_DEPTH {
        match db.hir(hir) {
            Hir::Reference(symbol) => match db.symbol(*symbol) {
                Symbol::Binding(binding) => hir = binding.value.hir,
                Symbol::Constant(constant) => hir = constant.value.hir,
                _ => return None,
            },
            Hir::Cast(inner) => hir = *inner,
            Hir::Const(expression) => hir = expression.result.unwrap_or(expression.value),
            Hir::Nil | Hir::Bool(false) => return Some(Vec::new()),
            Hir::Bool(true) => return Some(vec![1]),
            Hir::Int(number) => {
                let bytes = number.to_signed_bytes_be();
                return Some(if bytes == [0] { Vec::new() } else { bytes });
            }
            Hir::Bytes(bytes) => return Some(bytes.clone()),
            Hir::String(text) => return Some(text.as_bytes().to_vec()),
            _ => return None,
        }
    }
    None
}

/// The part of one of the entrypoint's `#[curried]` parameters that a node reads as it is,
/// through bindings and casts: the parameter, and where the part is laid out in it. A cast has
/// no effect on the value, so the layout says which part it is whatever the fields are called.
fn curried_place(
    db: &Database,
    value: HirId,
    curried: &HashSet<SymbolId>,
) -> Option<(SymbolId, Vec<TypePath>)> {
    let mut hir = value;
    let mut path: Vec<TypePath> = Vec::new();
    for _ in 0..2 * CALLEE_DEPTH {
        match db.hir(hir) {
            Hir::Reference(symbol) => match db.symbol(*symbol) {
                Symbol::Binding(binding) => hir = binding.value.hir,
                Symbol::Parameter(_) if curried.contains(symbol) => return Some((*symbol, path)),
                _ => return None,
            },
            Hir::Cast(inner) => hir = *inner,
            // The outer access reads a part of what the inner one reads
            Hir::FieldAccess(access) => match &access.kind {
                FieldKind::Path(steps) => {
                    path.splice(0..0, steps.iter().copied());
                    hir = access.value;
                }
                FieldKind::Length => return None,
            },
            _ => return None,
        }
    }
    None
}

/// Which amount an assertion fixes, as a name that two assertions share only if they fix the
/// same one: the atom that it's written as; else the part of a `#[curried]` parameter that it
/// reads; else the value that it is (see `Walker::identity`), which another node that computes
/// the same amount doesn't share; else the walk of the struct itself, which nothing shares.
fn fixed_amount_key(
    db: &Database,
    node: Option<HirId>,
    identity: Option<u64>,
    curried: &HashSet<SymbolId>,
    instance: usize,
) -> String {
    if let Some(node) = node {
        if let Some(atom) = written_atom(db, node) {
            return format!("atom {}", hex(&atom));
        }
        if let Some((parameter, path)) = curried_place(db, node, curried) {
            let steps: String = path
                .iter()
                .map(|step| match step {
                    TypePath::First => 'f',
                    TypePath::Rest => 'r',
                })
                .collect();
            return format!("curried {} {steps}", parameter.index());
        }
    }
    match identity {
        Some(identity) => format!("value {identity:016x}"),
        None => format!("walk {instance}"),
    }
}

/// What can be told of a signature's message from how it's written, for whether two messages
/// can be the same one: atoms that are written as literals, pairs, and the standard library's
/// `tree_hash` of such a tree. Anything else, such as a parameter, can be anything.
#[derive(Clone, PartialEq, Eq, Hash)]
enum MessageShape {
    Atom(Vec<u8>),
    Pair(Box<MessageShape>, Box<MessageShape>),
    Hash(Box<MessageShape>),
    Unknown,
}

/// The nodes that `message_shape` looks at for one message.
const MESSAGE_NODE_CAP: usize = 256;

/// The shape of a message, through bindings, constants, casts and const expressions. A
/// parameter of a helper holds whatever it's called with, so it's unknown.
fn message_shape(db: &Database, value: HirId, budget: &mut usize) -> MessageShape {
    let mut hir = value;
    loop {
        let Some(left) = budget.checked_sub(1) else {
            return MessageShape::Unknown;
        };
        *budget = left;
        match db.hir(hir) {
            Hir::Reference(symbol) => match db.symbol(*symbol) {
                Symbol::Binding(binding) => hir = binding.value.hir,
                Symbol::Constant(constant) => hir = constant.value.hir,
                _ => return MessageShape::Unknown,
            },
            Hir::Cast(inner) => hir = *inner,
            Hir::Const(expression) => hir = expression.value,
            Hir::Nil | Hir::Bool(_) | Hir::Int(_) | Hir::Bytes(_) | Hir::String(_) => {
                return written_atom(db, hir).map_or(MessageShape::Unknown, MessageShape::Atom);
            }
            Hir::Pair(first, rest) => {
                let first = message_shape(db, *first, budget);
                let rest = message_shape(db, *rest, budget);
                return MessageShape::Pair(Box::new(first), Box::new(rest));
            }
            Hir::List(list) => {
                // The last item of a list that doesn't end in nil is the rest of it
                let mut items = list.items.iter().rev();
                let mut shape = if list.nil_terminated {
                    MessageShape::Atom(Vec::new())
                } else {
                    match items.next() {
                        Some(&last) => message_shape(db, last, budget),
                        None => return MessageShape::Unknown,
                    }
                };
                for &item in items {
                    let item = message_shape(db, item, budget);
                    shape = MessageShape::Pair(Box::new(item), Box::new(shape));
                }
                return shape;
            }
            Hir::FunctionCall(call) => {
                let mut callee = call.function;
                while let Hir::Cast(inner) = db.hir(callee) {
                    callee = *inner;
                }
                let is_tree_hash = match db.hir(callee) {
                    Hir::Reference(symbol) => match db.symbol(*symbol) {
                        Symbol::Function(function) => is_std_tree_hash(db, function),
                        _ => false,
                    },
                    _ => false,
                };
                return match call.args.as_slice() {
                    &[arg] if is_tree_hash => {
                        MessageShape::Hash(Box::new(message_shape(db, arg, budget)))
                    }
                    _ => MessageShape::Unknown,
                };
            }
            _ => return MessageShape::Unknown,
        }
    }
}

/// Whether two messages can't be the same one, whatever the solution is: two different atoms, an
/// atom and a pair, two pairs with a part that differs, or the tree hashes of two trees that
/// differ, since a tree hash says which tree it's of.
fn shapes_differ(a: &MessageShape, b: &MessageShape) -> bool {
    match (a, b) {
        (MessageShape::Atom(a), MessageShape::Atom(b)) => a != b,
        (MessageShape::Atom(_) | MessageShape::Hash(_), MessageShape::Pair(..))
        | (MessageShape::Pair(..), MessageShape::Atom(_) | MessageShape::Hash(_)) => true,
        (MessageShape::Pair(a, c), MessageShape::Pair(b, d)) => {
            shapes_differ(a, b) || shapes_differ(c, d)
        }
        (MessageShape::Hash(a), MessageShape::Hash(b)) => shapes_differ(a, b),
        _ => false,
    }
}

/// A walk of a signature that doesn't say what the coin holds, as `unsigned_fees` judges it: its
/// opcode, its message, whether something says the amount by itself on every path that outputs
/// it (`(amount said)`), and the amounts that are fixed on every such path, each as the path of
/// its flow.
#[derive(Clone, PartialEq, Eq, Hash)]
struct BlindSignature {
    opcode: i64,
    message: MessageShape,
    said: bool,
    fixed: Vec<Vec<String>>,
}

/// The first part of the path of the flow of an assertion that fixes the coin's amount: for any
/// coin, and for a coin with the same curried values only. The second part says which amount.
const AMOUNT_FIXED: &str = "(amount fixed)";
const AMOUNT_FIXED_HERE: &str = "(amount fixed for this puzzle)";

/// Whether a struct initializer of a signature that doesn't say what the coin holds can be
/// reached from a node: the question that `unsigned_fee` asks only comes up where one is built.
fn builds_amount_blind_signature(db: &mut Database, root: HirId) -> bool {
    let mut structs: Vec<HirId> = Vec::new();
    let mut visited: HashSet<HirId> = HashSet::new();
    let mut stack = vec![root];
    while let Some(hir) = stack.pop() {
        if !visited.insert(hir) {
            continue;
        }
        let node = db.hir(hir);
        match node {
            Hir::Reference(symbol) => match db.symbol(*symbol) {
                Symbol::Binding(binding) => stack.push(binding.value.hir),
                Symbol::Constant(constant) => stack.push(constant.value.hir),
                Symbol::Function(function) => stack.push(function.body),
                _ => {}
            },
            Hir::Lambda(symbol) | Hir::Program(symbol) => {
                if let Symbol::Function(function) = db.symbol(*symbol) {
                    stack.push(function.body);
                }
            }
            Hir::Block(block) => {
                for statement in &block.statements {
                    if let Statement::Let(symbol, _) = statement
                        && let Symbol::Binding(binding) = db.symbol(*symbol)
                    {
                        stack.push(binding.value.hir);
                    }
                }
            }
            Hir::Struct(_) => structs.push(hir),
            _ => {}
        }
        stack.extend(node.children());
    }
    structs.into_iter().any(|hir| {
        classify(db, hir)
            .and_then(|(_, ty)| variant_opcode(db, ty))
            .is_some_and(|opcode| AMOUNT_BLIND_SIGNATURES.contains(&opcode))
    })
}

/// The signatures that don't say what the coin holds, and that are output on some path with
/// nothing else that does, from the fields recorded for every struct in output position (see
/// `Asserted` and "Signatures that don't say what the coin holds" in the module docs).
///
/// Four things say what the coin holds, each a binding of a flow in the region that it's
/// built in, so the must analysis that `malleable_condition` has for its bindings says which of
/// them are output on every path that outputs a signature. An amount that the puzzle fixes is a
/// flow of its own for each amount, so two branches that fix different ones say nothing in
/// common; the other three share one flow. The signatures that may be output are then compared
/// with each other, since one is as valid on another path that asks for the same message:
///
/// - a signature whose message ends with the amount or the coin's id, by a key that the solution
///   doesn't choose;
/// - an assertion of the coin's amount, or of its id, whose value holds no solution data: the
///   puzzle knows what the coin holds. If the value is built from a `#[curried]` value, that's
///   only so for a coin with the same curried values, which `AggSigParent` and `AggSigUnsafe`
///   don't require;
/// - such an assertion whose value is all covered by a signature, of any kind, by a key that the
///   solution doesn't choose: whoever signs is told the amount;
/// - a `CreateCoin` whose amount is built from the asserted amount on every path that it takes:
///   it's created with what's left, so nothing more goes to the fee if the coin holds more.
#[allow(clippy::too_many_arguments)]
fn unsigned_fees(
    db: &mut Database,
    asserted: &[Asserted],
    elements: &[TypeId],
    elements_overflow: bool,
    cache: &mut HashMap<HirId, Option<Classified>>,
    regions: &[Region],
    children: &[Vec<usize>],
    must_amount: &[Option<Flows>],
    curried: &HashSet<SymbolId>,
    entrypoint: SymbolId,
    body: HirId,
) -> Vec<UnsignedFee> {
    let mut classified_of: HashMap<HirId, Option<Classified>> = HashMap::new();
    for record in asserted {
        classified_of
            .entry(record.hir)
            .or_insert_with(|| classify_struct(db, record.hir, elements, elements_overflow, cache));
    }
    let opcode_of = |record: &Asserted| {
        classified_of[&record.hir]
            .as_ref()
            .filter(|classified| classified.is_condition)
            .and_then(|classified| classified.opcode)
    };
    // Nearly every puzzle signs with `AggSigMe`, or not at all: nothing to judge
    if !asserted
        .iter()
        .any(|record| opcode_of(record).is_some_and(|op| AMOUNT_BLIND_SIGNATURES.contains(&op)))
    {
        return Vec::new();
    }
    // Inside of another condition's fields, or of a struct that's an item of the list without
    // being a condition, it's data
    let data: Vec<bool> = asserted
        .iter()
        .map(|record| {
            record.enclosing.iter().any(|&(enclosing, item)| {
                classify_struct(db, enclosing, elements, elements_overflow, cache)
                    .is_some_and(|classified| classified.is_condition || (item && !record.given))
            })
        })
        .collect();
    // The records of each walk of a struct
    let mut instances: Vec<Vec<usize>> = Vec::new();
    let mut instance_index: HashMap<usize, usize> = HashMap::new();
    for (index, record) in asserted.iter().enumerate() {
        let slot = *instance_index.entry(record.instance).or_insert_with(|| {
            instances.push(Vec::new());
            instances.len() - 1
        });
        instances[slot].push(index);
    }
    // Whether a struct is one that's output wherever its region is: in true output position (as
    // for `binding_allowed`), and not what a fold or a recursion may drop, or what's only passed
    // to a recursive call. Only that says something on every path through the region.
    let output = |indices: &[usize]| {
        indices.iter().all(|&index| {
            let record = &asserted[index];
            record.structure && record.kept && !record.from_cut && !data[index]
        }) && !region_raises(asserted[indices[0]].region, regions)
    };
    // The record of the field that's laid out in exactly the slot that the opcode reads, as it's
    // written in the initializer
    let argument = |classified: &Classified, indices: &[usize], slot: &[TypePath]| {
        let name = classified.field_at(slot)?;
        indices
            .iter()
            .map(|&index| &asserted[index])
            .find(|record| !record.synthetic && record.field == name)
    };
    // The same, or the field of that name that a struct update takes from the value that it
    // updates (`CreateCoin { ...base, puzzle_hash }`), which holds what a field access on that
    // value reads and is built from what's written for it there. The part of a spread field
    // that's laid out in the slot has another name (`ARGUMENT_INSIDE`), and isn't one.
    let argument_or_taken = |classified: &Classified, indices: &[usize], slot: &[TypePath]| {
        let name = classified.field_at(slot)?;
        indices
            .iter()
            .map(|&index| &asserted[index])
            .find(|record| record.field == name)
    };
    // A signature is by a key that the solution doesn't choose when nothing from the solution,
    // and nothing that the analysis can't see, is in the slot of the key, in a field that the
    // slot is a part of, or in a spread, which can put anything there
    let trusted = |classified: &Classified, indices: &[usize]| {
        classified.field_at(&FIRST_ARGUMENT).is_some()
            && !indices.iter().any(|&index| {
                let record = &asserted[index];
                (classified.holds(&record.field, &FIRST_ARGUMENT) || record.field == "(spread)")
                    && (!record.whole.taint.is_empty() || record.unknown)
            })
    };

    let must_sets = |entries: &[Vec<Flow>], noarg: &[Vec<Flow>]| -> Vec<Option<Flows>> {
        let mut must_noarg: Vec<Option<Flows>> = vec![None; regions.len()];
        for region in 0..regions.len() {
            must_of(region, regions, children, noarg, &mut must_noarg, None);
        }
        let mut must: Vec<Option<Flows>> = vec![None; regions.len()];
        for region in 0..regions.len() {
            must_of(
                region,
                regions,
                children,
                entries,
                &mut must,
                Some(&must_noarg),
            );
        }
        must
    };

    // What's signed, by any kind of signature: the solution data that's structurally in the
    // message of one whose key is trusted
    let mut signed_entries: Vec<Vec<Flow>> = vec![Vec::new(); regions.len()];
    let mut signed_noarg: Vec<Vec<Flow>> = vec![Vec::new(); regions.len()];
    for indices in &instances {
        let first = &asserted[indices[0]];
        let Some(classified) = &classified_of[&first.hir] else {
            continue;
        };
        if !classified.is_condition
            || !classified
                .opcode
                .is_some_and(|op| AGGSIG_OPCODES.contains(&op))
            || !output(indices)
            || !trusted(classified, indices)
        {
            continue;
        }
        let Some(message) = argument(classified, indices, &SECOND_ARGUMENT) else {
            continue;
        };
        let flows = message
            .whole
            .taint
            .iter()
            .filter(|entry| entry.structural)
            .map(|entry| (entry.parameter, entry.path.clone(), entry.loop_root.clone()));
        for flow in flows {
            if !message.via_arg {
                signed_noarg[message.region].push(flow.clone());
            }
            signed_entries[message.region].push(flow);
        }
    }
    let must_signed = must_sets(&signed_entries, &signed_noarg);
    let no_cut_bindings: Vec<Vec<Flow>> = vec![Vec::new(); regions.len()];
    let signed_coverage = Coverage {
        regions,
        must: &must_signed,
        cut_bindings: &no_cut_bindings,
    };
    // The values from the solution that are asserted to be the coin's amount as they are: the
    // same one on every path that the asserted value takes
    let mut own_entries: Vec<Vec<Flow>> = vec![Vec::new(); regions.len()];
    let mut own_noarg: Vec<Vec<Flow>> = vec![Vec::new(); regions.len()];
    for indices in &instances {
        let first = &asserted[indices[0]];
        let Some(classified) = &classified_of[&first.hir] else {
            continue;
        };
        if !classified.is_condition
            || !matches!(
                classified.opcode,
                Some(ASSERT_MY_AMOUNT | ASSERT_MY_COIN_ID)
            )
            || !output(indices)
        {
            continue;
        }
        let Some(record) = argument(classified, indices, &FIRST_ARGUMENT) else {
            continue;
        };
        let (paths, unknown) = match (classified.opcode, &record.coin) {
            (Some(ASSERT_MY_COIN_ID), Some(coin)) => (&coin.amount, coin.unknown_amount),
            (Some(ASSERT_MY_COIN_ID), None) => continue,
            _ => (&record.paths, record.unknown),
        };
        let mut exact: Option<&Entry> = None;
        let is_exact = !unknown
            && paths.iter().all(|path| {
                let Some(entry) = path.taint.iter().next() else {
                    return false;
                };
                let same = exact.is_none_or(|known| known == entry);
                exact = Some(entry);
                same && path.pure
                    && !path.chosen_elsewhere()
                    && path.taint.len() == 1
                    && entry.loop_root.is_empty()
                    && !path.is_inexact(entry)
            });
        if let (true, Some(entry)) = (is_exact, exact) {
            let flow: Flow = (entry.parameter, entry.path.clone(), Vec::new());
            if !record.via_arg {
                own_noarg[record.region].push(flow.clone());
            }
            own_entries[record.region].push(flow);
        }
    }
    let must_own = must_sets(&own_entries, &own_noarg);
    let own_coverage = Coverage {
        regions,
        must: &must_own,
        cut_bindings: &no_cut_bindings,
    };
    let holds = |must: &[Option<Flows>], mut region: usize, flow: &Flow| loop {
        if must[region]
            .as_ref()
            .is_some_and(|flows| flows.contains(flow))
        {
            return true;
        }
        match regions[region].parent {
            Some(parent) => region = parent,
            None => return false,
        }
    };

    // What says what the coin holds. A signature that covers the amount, an assertion of an
    // amount that's signed and a coin that's created with what's left each do so by themselves,
    // whatever another path says: they're one flow. An assertion of an amount that the puzzle
    // fixes only says that the coin holds that amount, so it's a flow of its own for each amount
    // (see `fixed_amount_key`), and two branches that fix different amounts have nothing in
    // common: the solution picks the branch, and with it the coin that the signature spends. One
    // that's fixed by a curried value is so for a coin with the same curried values only.
    let said: Flow = (entrypoint, vec!["(amount said)".to_string()], Vec::new());
    let fixed_flow = |here: bool, key: String| -> Flow {
        let kind = if here {
            AMOUNT_FIXED_HERE
        } else {
            AMOUNT_FIXED
        };
        (entrypoint, vec![kind.to_string(), key], Vec::new())
    };
    let mut said_entries: Vec<Vec<Flow>> = vec![Vec::new(); regions.len()];
    let mut said_noarg: Vec<Vec<Flow>> = vec![Vec::new(); regions.len()];
    for indices in &instances {
        let first = &asserted[indices[0]];
        let Some(classified) = &classified_of[&first.hir] else {
            continue;
        };
        let Some(opcode) = classified.opcode else {
            continue;
        };
        if !classified.is_condition || !output(indices) {
            continue;
        }
        let flow = if AMOUNT_SIGNATURES.contains(&opcode) {
            trusted(classified, indices).then(|| said.clone())
        } else if opcode == ASSERT_MY_AMOUNT || opcode == ASSERT_MY_COIN_ID {
            let Some(record) = argument(classified, indices, &FIRST_ARGUMENT) else {
                continue;
            };
            // The amount of an id that's built with `coinid` on every path, or the id itself
            let (paths, unknown) = match (opcode, &record.coin) {
                (ASSERT_MY_COIN_ID, Some(coin)) => (&coin.amount, coin.unknown_amount),
                _ => (&record.paths, record.unknown),
            };
            // What the value can depend on, by what's written: every parameter that's read
            // where it's computed, also by the condition of an `if` that picks it, which leaves
            // no solution data in it. A parameter of a helper holds whatever it's called with.
            let reads = match db.hir(record.hir) {
                Hir::Struct(initializer) => initializer
                    .fields
                    .iter()
                    .find(|field| field.name == record.field)
                    .map(|field| {
                        // Only the amount of an id, where the value is one
                        let node = if opcode == ASSERT_MY_COIN_ID {
                            written_amount(db, field.value)
                        } else {
                            field.value
                        };
                        reachable_symbols(db, node, &[]).1
                    }),
                _ => None,
            };
            let fixed = !unknown
                && paths
                    .iter()
                    .all(|path| path.taint.is_empty() && !path.chosen_elsewhere())
                && reads
                    .as_ref()
                    .is_some_and(|reads| reads.iter().all(|read| curried.contains(read)));
            // A value from the solution as it is, on every path, that whoever signs is told
            let is_signed = !unknown
                && paths.iter().all(|path| {
                    path.pure
                        && !path.chosen_elsewhere()
                        && path.taint.len() == 1
                        && path.taint.iter().all(|entry| {
                            !path.is_inexact(entry)
                                && bound_at(
                                    record.region,
                                    entry.parameter,
                                    &entry.path,
                                    &entry.loop_root,
                                    &signed_coverage,
                                    false,
                                )
                        })
                });
            if fixed {
                let constant = reads.is_some_and(|reads| reads.is_empty());
                // Which amount: the one in the `coinid` that the id is written as, the one that
                // every `coinid` of the id is given, or the id itself, which is another coin
                let written = match db.hir(record.hir) {
                    Hir::Struct(initializer) => initializer
                        .fields
                        .iter()
                        .find(|field| field.name == record.field)
                        .map(|field| field.value),
                    _ => None,
                };
                let (node, identity, what) = match (opcode, &record.coin) {
                    (ASSERT_MY_COIN_ID, Some(coin)) => (
                        written
                            .map(|value| written_amount(db, value))
                            .filter(|amount| Some(*amount) != written),
                        coin.amount_identity,
                        "amount",
                    ),
                    (ASSERT_MY_COIN_ID, None) => (written, record.identity, "id"),
                    _ => (written, record.identity, "amount"),
                };
                let key = fixed_amount_key(db, node, identity, curried, first.instance);
                Some(fixed_flow(!constant, format!("{what} {key}")))
            } else {
                is_signed.then(|| said.clone())
            }
        } else if opcode == CREATE_COIN {
            let Some(amount) = argument_or_taken(classified, indices, &SECOND_ARGUMENT) else {
                continue;
            };
            // Built from the very value that's asserted, by arithmetic, on every path that it
            // takes: what's asserted can be computed (`let total = a + b`)
            let same = amount.built_from.iter().any(|&identity| {
                holds(
                    must_amount,
                    amount.region,
                    &same_value_flow(entrypoint, identity),
                )
            });
            // Or it holds, on every path, the value from the solution that's asserted as it is,
            // which can be written twice (`claim.amount`). A value that the asserted amount is
            // only computed from isn't one: with `a + b` asserted, `a - spent` stays the same
            // when the coin holds more.
            let held = amount.paths.iter().all(|path| {
                !path.chosen_elsewhere()
                    && path.taint.iter().any(|entry| {
                        !path.is_inexact(entry)
                            && bound_at(
                                amount.region,
                                entry.parameter,
                                &entry.path,
                                &entry.loop_root,
                                &own_coverage,
                                false,
                            )
                    })
            });
            (same || held).then(|| said.clone())
        } else {
            None
        };
        if let Some(flow) = flow {
            if !first.via_arg {
                said_noarg[first.region].push(flow.clone());
            }
            said_entries[first.region].push(flow);
        }
    }
    let must_said = must_sets(&said_entries, &said_noarg);

    // Each signature that may be output, with what's said on every path that outputs it: what
    // says the amount by itself, and the amounts that are fixed there. Walks that agree in all
    // of it are judged once.
    let mut profiles: Vec<BlindSignature> = Vec::new();
    let mut profile_index: HashMap<BlindSignature, usize> = HashMap::new();
    let mut blind: Vec<(usize, usize)> = Vec::new();
    for (slot, indices) in instances.iter().enumerate() {
        let first = &asserted[indices[0]];
        let Some(classified) = &classified_of[&first.hir] else {
            continue;
        };
        let Some(opcode) = classified.opcode else {
            continue;
        };
        // Wherever it may be output: also what a fold may drop, and what a call is given
        if !classified.is_condition
            || !AMOUNT_BLIND_SIGNATURES.contains(&opcode)
            || data[indices[0]]
            || region_raises(first.region, regions)
        {
            continue;
        }
        let mut fixed: Vec<Vec<String>> = Vec::new();
        let mut region = Some(first.region);
        while let Some(current) = region {
            for (_, path, _) in must_said[current].iter().flatten() {
                let counts = path.first().is_some_and(|kind| {
                    kind == AMOUNT_FIXED
                        || (kind == AMOUNT_FIXED_HERE && PUZZLE_SIGNATURES.contains(&opcode))
                });
                if counts && !fixed.contains(path) {
                    fixed.push(path.clone());
                }
            }
            region = regions[current].parent;
        }
        fixed.sort();
        // The message as it's written in the initializer; one that isn't can be anything
        let message = match db.hir(first.hir) {
            Hir::Struct(initializer) => classified
                .field_at(&SECOND_ARGUMENT)
                .and_then(|name| initializer.fields.iter().find(|field| field.name == name))
                .map(|field| field.value),
            _ => None,
        };
        let mut budget = MESSAGE_NODE_CAP;
        let profile = BlindSignature {
            opcode,
            message: message.map_or(MessageShape::Unknown, |message| {
                message_shape(db, message, &mut budget)
            }),
            said: holds(&must_said, first.region, &said),
            fixed,
        };
        let known = profile_index.get(&profile).copied();
        let index = known.unwrap_or_else(|| {
            profiles.push(profile.clone());
            profile_index.insert(profile, profiles.len() - 1);
            profiles.len() - 1
        });
        blind.push((slot, index));
    }
    // A signature is as valid on another path that asks for it: one of the same kind whose
    // message can be the same, by any key, since two keys can be the same one. Unsigned solution
    // data can pick that path, so what's said has to hold there too. Either something says the
    // amount by itself on each of them, or all of them fix the same amount.
    let covered: Vec<bool> = profiles
        .iter()
        .map(|profile| {
            let others = || {
                profiles.iter().filter(|other| {
                    other.opcode == profile.opcode
                        && !shapes_differ(&other.message, &profile.message)
                })
            };
            others().all(|other| other.said)
                || profile
                    .fixed
                    .iter()
                    .any(|amount| others().all(|other| other.fixed.contains(amount)))
        })
        .collect();

    let mut fees: Vec<UnsignedFee> = Vec::new();
    let mut seen = HashSet::new();
    for (slot, profile) in blind {
        if covered[profile] {
            continue;
        }
        let indices = &instances[slot];
        let first = &asserted[indices[0]];
        let Some(classified) = &classified_of[&first.hir] else {
            continue;
        };
        let opcode = profiles[profile].opcode;
        let own_srcloc = db.hir_srcloc(first.hir).cloned();
        let srcloc = match own_srcloc {
            Some(srcloc) if matches!(srcloc.source.kind, SourceKind::File(_)) => Some(srcloc),
            own_srcloc => first
                .fallback_srcloc
                .clone()
                .or(own_srcloc)
                .or_else(|| db.hir_srcloc(body).cloned()),
        };
        let Some(srcloc) = srcloc else {
            continue;
        };
        if !seen.insert((
            format!("{:?}", srcloc.source.kind),
            srcloc.span.start,
            opcode,
        )) {
            continue;
        }
        fees.push(UnsignedFee {
            condition: classified.variant.clone(),
            opcode,
            srcloc,
        });
    }
    // Reported in source order, so the diagnostics don't depend on hash iteration order
    fees.sort_by_key(|finding| {
        (
            format!("{:?}", finding.srcloc.source.kind),
            finding.srcloc.span.start,
            finding.opcode,
        )
    });
    fees
}

/// What a struct initializer constructs, once classified: its variant name without the enum's
/// qualification, its opcode (the variant's discriminant, which is what the chain sees), and
/// whether it's a variant of the element type the return type lists.
#[derive(Clone)]
struct Classified {
    variant: String,
    opcode: Option<i64>,
    is_condition: bool,
    /// Where each of the variant's fields is laid out: the slots the opcode reads on chain, so a
    /// spoofed variant can't move the key or the pin to another slot by renaming its fields. If the
    /// last field is spread, or the variant is laid out as a tree, a slot can be only a part of a
    /// field, whose whole value never binds.
    fields: HashMap<String, Vec<TypePath>>,
}

impl Classified {
    /// The field that's laid out in exactly the slot.
    fn field_at(&self, slot: &[TypePath]) -> Option<&str> {
        let (name, _) = self.fields.iter().find(|(_, path)| path[..] == *slot)?;
        Some(name)
    }

    /// Whether the slot is the field, or a part of it.
    fn holds(&self, field: &str, slot: &[TypePath]) -> bool {
        self.fields
            .get(field)
            .is_some_and(|path| slot.starts_with(path))
    }
}

/// Classify a struct initializer, caching the result: the same struct is classified once per
/// analysis, and enclosing structs are classified on demand.
fn classify_struct(
    db: &mut Database,
    hir: HirId,
    elements: &[TypeId],
    elements_overflow: bool,
    cache: &mut HashMap<HirId, Option<Classified>>,
) -> Option<Classified> {
    if let Some(cached) = cache.get(&hir) {
        return cached.clone();
    }
    let classified = classify(db, hir).map(|(variant, variant_type)| {
        Classified {
            variant,
            opcode: variant_opcode(db, variant_type),
            // An overflowed return-type walk fails closed: every struct is a condition.
            is_condition: elements_overflow
                || elements
                    .iter()
                    .any(|element| is_member(db, *element, variant_type, &mut HashSet::new())),
            fields: field_paths(db, variant_type),
        }
    });
    cache.insert(hir, classified.clone());
    classified
}

/// Whether a candidate's struct is in true output position, so its flows can bind: the walk
/// reached it through output structure (not the fallback that walks a whole base), and no
/// enclosing struct is a condition — a condition's fields are data on chain, so a condition
/// nested inside one (an `AggSigMe` in a `Remark`'s rest) is data too and binds nothing.
fn binding_allowed(
    db: &mut Database,
    candidate: &Candidate,
    elements: &[TypeId],
    elements_overflow: bool,
    cache: &mut HashMap<HirId, Option<Classified>>,
) -> bool {
    if !candidate.structure {
        return false;
    }
    if candidate.enclosing.iter().any(|&(enclosing, _)| {
        classify_struct(db, enclosing, elements, elements_overflow, cache)
            .is_some_and(|classified| classified.is_condition)
    }) {
        return false;
    }
    // A struct walked in item position is read on chain as one condition whose opcode is its
    // first field, so when it isn't a condition its fields are data: a condition nested inside
    // one (an `AggSigMe` in a plain struct's field, output as a list item) signs nothing. A
    // struct that encloses the output without being an item itself (a returned struct whose
    // conditions field is spliced into the output) doesn't make its fields data.
    !candidate.enclosing.iter().any(|&(enclosing, item)| {
        item && classify_struct(db, enclosing, elements, elements_overflow, cache)
            .is_some_and(|classified| !classified.is_condition)
    })
}

/// The types that values are cast to and from. If the value is only a part of what's cast to the
/// type, that's where in it the part is (see `ReadAs`).
type Casts = HashSet<(TypeId, Vec<TypePath>, TypeId)>;

/// What a value is read as: a type, or a part of one.
#[derive(Clone)]
struct ReadAs {
    ty: TypeId,
    /// Where in the type the value is, if it's a part of a list, tuple or struct that's read as it.
    path: Vec<TypePath>,
    /// Where in the value is what's read as the type, if only a part of the value is.
    from: Vec<TypePath>,
}

/// The parts of a substituted type at a path, and whether any of them is inside of a condition.
fn types_at(
    db: &Database,
    ty: TypeId,
    path: &[TypePath],
    elements: &[TypeId],
) -> (Vec<TypeId>, bool) {
    let mut types = vec![ty];
    let mut in_condition = false;
    for step in path {
        let mut parts = Vec::new();
        let mut visited = HashSet::new();
        while let Some(ty) = types.pop() {
            if !visited.insert(ty) {
                continue;
            }
            match db.ty(ty) {
                Type::Ref(inner) => types.push(*inner),
                Type::Alias(alias) => types.push(alias.inner),
                Type::Union(union) => types.extend(union.types.iter().copied()),
                Type::Struct(struct_) => {
                    in_condition |= is_variant(db, struct_, elements);
                    types.push(struct_.inner);
                }
                Type::Pair(pair) => parts.push(match step {
                    TypePath::First => pair.first,
                    TypePath::Rest => pair.rest,
                }),
                _ => {}
            }
        }
        types = parts;
    }
    (types, in_condition)
}

/// Whether a struct is an enum variant or a variant of the element type.
fn is_variant(db: &Database, struct_: &rue_types::Struct, elements: &[TypeId]) -> bool {
    struct_.fields.contains(DISCRIMINANT_FIELD)
        || elements
            .iter()
            .any(|&element| is_member(db, element, struct_.semantic, &mut HashSet::new()))
}

/// The structs that are read as conditions through some casts, by their declared type: the ones laid
/// out where the type they're cast to has a condition.
///
/// A struct found by one cast is a condition for the others too, such as `Pay` in
/// `(other as Pay) as Condition`, so this repeats until no more are found.
///
/// Also the structs that are read as only a part of a condition, such as everything after its opcode,
/// and the tuples and lists that are read as conditions, which don't have a declared type.
fn cast_conditions(
    db: &mut Database,
    casts: Casts,
    elements: &[TypeId],
) -> (HashSet<TypeId>, HashSet<TypeId>, HashSet<TypeId>) {
    let mut casts: Vec<(TypeId, Vec<TypePath>, TypeId)> = casts.into_iter().collect();
    casts.sort_unstable_by(|(to, path, from), (other_to, other_path, other_from)| {
        (to.index(), path, from.index()).cmp(&(other_to.index(), other_path, other_from.index()))
    });

    // Once for the whole type, since a recursive one is only a cycle once it's substituted
    let mut substituted = HashMap::new();
    let mut compared = Vec::new();
    let mut seen = HashSet::new();
    let mut parts = HashSet::new();
    let mut tuples = HashSet::new();
    for (to, path, from) in casts {
        let [to, from] = [to, from].map(|ty| {
            *substituted
                .entry(ty)
                .or_insert_with(|| rue_types::substitute(db.types_mut(), ty))
        });
        let structs = structs_in(db, from);
        let (types, in_condition) = types_at(db, to, &path, elements);
        // Data without a struct or a tuple that opens with an atom in it, such as a `List<Int>`, has
        // nothing to be recognized by once it's read as conditions, so it's remembered as a whole
        if structs.is_empty()
            && !may_hold_conditions(db, from, elements)
            && types.iter().any(|&to| names_conditions(db, to, elements))
        {
            tuples.insert(from);
        }
        if in_condition {
            parts.extend(structs);
        }
        for to in types {
            if seen.insert((to, from)) {
                compared.push((to, from));
            }
        }
    }

    let mut found = HashSet::new();
    loop {
        let before = found.len();
        for &(to, from) in &compared {
            if !compare_cast(db, to, from, elements, &mut found, &mut tuples) {
                // Too large to compare, so any of them can be (fail closed)
                found.extend(structs_in(db, from));
            }
        }
        if found.len() == before {
            return (found, parts, tuples);
        }
    }
}

/// Follows both sides of a cast at once, and collects the structs on the inner side that are laid
/// out where the outer side has a condition: an enum variant, a variant of the element type or a
/// struct that's already been found. False if the types are too large to follow.
fn compare_cast(
    db: &Database,
    to: TypeId,
    from: TypeId,
    elements: &[TypeId],
    found: &mut HashSet<TypeId>,
    tuples: &mut HashSet<TypeId>,
) -> bool {
    let is_variant = |struct_: &rue_types::Struct| is_variant(db, struct_, elements);
    let mut visited = HashSet::new();
    // The last is the struct that the inner type is a part of, but not a field's whole struct
    let mut stack: Vec<(TypeId, TypeId, Option<TypeId>)> = vec![(to, from, None)];
    while let Some((to, from, owner)) = stack.pop() {
        let (to, from) = (resolved_type(db, to), resolved_type(db, from));
        if !visited.insert((to, from, owner)) {
            continue;
        }
        if visited.len() > COLLECT_NODE_CAP {
            return false;
        }
        let mut members = Vec::new();
        shape_members(db, to, FIELDS_DEPTH, &mut members);
        match db.ty(from) {
            Type::Union(union) => {
                stack.extend(union.types.iter().map(|&member| (to, member, owner)));
            }
            Type::Struct(struct_) => {
                let mut is_condition = false;
                let mut is_same = false;
                for member in members {
                    if let Type::Struct(member) = db.ty(member) {
                        is_same |= member.semantic == struct_.semantic;
                        is_condition |= found.contains(&member.semantic) || is_variant(member);
                    }
                }
                if !is_condition {
                    stack.push((to, struct_.inner, Some(struct_.semantic)));
                } else if !is_same || !struct_.fields.contains(DISCRIMINANT_FIELD) {
                    // A variant cast to its own enum is still the same variant, but a struct cast
                    // to a union with conditions can be narrowed to one
                    found.insert(struct_.semantic);
                }
            }
            Type::Pair(pair) => {
                // A condition starts with its opcode. A type such as `Condition | (Int, Condition)`
                // has a pair of its own that does too, whose rest is compared instead.
                let opens_with_atom = may_be_atom(db, pair.first)
                    && !members.iter().any(|&member| {
                        matches!(db.ty(member), Type::Pair(to)
                            if may_be_atom(db, to.first)
                                && !matches!(db.ty(resolved_type(db, to.rest)), Type::Any)
                                && reaches_variant(db, to.rest))
                    });
                let mut is_condition = false;
                for member in members {
                    match db.ty(member) {
                        Type::Struct(struct_) if is_variant(struct_) => {
                            is_condition |= opens_with_atom;
                        }
                        Type::Struct(struct_) => {
                            is_condition |= opens_with_atom && found.contains(&struct_.semantic);
                            stack.push((struct_.inner, from, owner));
                        }
                        Type::Pair(to) => {
                            stack.push((to.first, pair.first, owner));
                            stack.push((to.rest, pair.rest, owner));
                        }
                        // Nested past what `shape_members` flattens
                        Type::Union(_) => stack.push((member, from, owner)),
                        _ => {}
                    }
                }
                // The condition isn't a struct of its own, but a part of one, such as the rest of
                // `(Int, Condition)`, or a tuple that ends in one
                if is_condition {
                    found.extend(owner);
                    found.extend(structs_in(db, from));
                    if owner.is_none() {
                        tuples.insert(from);
                    }
                }
            }
            // What the function returns is read as what the cast says that it does, and what it's
            // called with the other way around
            Type::Function(from) => {
                for member in members {
                    if let Type::Function(to) = db.ty(member) {
                        stack.push((to.ret, from.ret, None));
                        for (to, from) in to.params.iter().zip(&from.params) {
                            stack.push((from.ty, to.ty, None));
                        }
                    }
                }
            }
            _ => {}
        }
    }
    true
}

/// Whether one of the tuples, or of the lists that are read as conditions as a whole, is anywhere
/// inside of a substituted type, however it was allocated.
fn holds_tuple(db: &Database, ty: TypeId, tuples: &HashSet<TypeId>) -> bool {
    if tuples.is_empty() {
        return false;
    }
    let mut stack = vec![ty];
    let mut visited = HashSet::new();
    while let Some(ty) = stack.pop() {
        if !visited.insert(ty) {
            continue;
        }
        match db.ty(ty) {
            Type::Ref(inner) => stack.push(*inner),
            Type::Alias(alias) => stack.push(alias.inner),
            Type::Union(_) | Type::Pair(_)
                if tuples.iter().any(|&tuple| same_type(db, ty, tuple)) =>
            {
                return true;
            }
            Type::Union(union) => stack.extend(union.types.iter().copied()),
            Type::Pair(pair) => stack.extend([pair.first, pair.rest]),
            Type::Struct(struct_) => stack.push(struct_.inner),
            _ => {}
        }
    }
    false
}

/// Whether a value of the type can be an atom, such as a condition's opcode. A struct is one if its
/// only field is spread, and so is a variant of an enum without any fields.
fn may_be_atom(db: &Database, ty: TypeId) -> bool {
    let mut stack = vec![ty];
    let mut visited = HashSet::new();
    while let Some(ty) = stack.pop() {
        if !visited.insert(ty) {
            continue;
        }
        match db.ty(ty) {
            Type::Ref(inner) => stack.push(*inner),
            Type::Alias(alias) => stack.push(alias.inner),
            Type::Union(union) => stack.extend(union.types.iter().copied()),
            Type::Struct(struct_) => stack.push(struct_.inner),
            Type::Pair(_) | Type::Never => {}
            _ => return true,
        }
    }
    false
}

/// The structs anywhere inside a substituted type, by their declared type.
fn structs_in(db: &Database, ty: TypeId) -> HashSet<TypeId> {
    let mut structs = HashSet::new();
    let mut stack = vec![ty];
    let mut visited = HashSet::new();
    while let Some(ty) = stack.pop() {
        if !visited.insert(ty) {
            continue;
        }
        match db.ty(ty) {
            Type::Ref(inner) => stack.push(*inner),
            Type::Alias(alias) => stack.push(alias.inner),
            Type::Union(union) => stack.extend(union.types.iter().copied()),
            Type::Pair(pair) => stack.extend([pair.first, pair.rest]),
            Type::Struct(struct_) => {
                structs.insert(struct_.semantic);
                stack.push(struct_.inner);
            }
            Type::Function(function) => {
                stack.push(function.ret);
                stack.extend(function.params.iter().map(|param| param.ty));
            }
            _ => {}
        }
    }
    structs
}

/// The variant a struct initializer constructs: its name, without the enum's qualification, and
/// its declared type, which is stable where the types arena isn't.
fn classify(db: &mut Database, hir: HirId) -> Option<(String, TypeId)> {
    let ty = match db.hir(hir) {
        Hir::Struct(initializer) => initializer.ty,
        _ => return None,
    };
    let semantic = rue_types::unwrap_semantic(db.types_mut(), ty, true);
    let Type::Struct(struct_) = db.ty(semantic) else {
        return None;
    };
    let name = struct_.name.as_ref()?.text();
    // The name is qualified by the enum, such as `Condition::CreateCoin`
    let name = name.rsplit("::").next().unwrap_or(name).to_string();
    Some((name, struct_.semantic))
}

/// The opcode of an enum variant: the value of its `{discriminant}` field's type, which is what
/// the chain sees — so classification by opcode can't be spoofed by a variant's name.
pub(super) fn variant_opcode(db: &mut Database, variant_type: TypeId) -> Option<i64> {
    let semantic = rue_types::unwrap_semantic(db.types_mut(), variant_type, true);
    let struct_ = match db.ty(semantic) {
        Type::Struct(struct_) => struct_.clone(),
        _ => return None,
    };
    let index = struct_.fields.get_index_of(DISCRIMINANT_FIELD)?;
    let field_types = rue_types::extract_field_types(db.types_mut(), &struct_);
    let mut current = *field_types.get(index)?.as_ref()?;
    let mut visited = HashSet::new();
    loop {
        if !visited.insert(current) {
            return None;
        }
        match db.ty(current) {
            Type::Ref(inner) => current = *inner,
            Type::Alias(alias) => current = alias.inner,
            Type::Atom(atom) => {
                return match &atom.restriction {
                    Some(AtomRestriction::Value(bytes)) => decode_clvm_int(bytes),
                    _ => None,
                };
            }
            _ => return None,
        }
    }
}

/// The integer a CLVM atom encodes: big-endian two's complement, empty for zero.
fn decode_clvm_int(bytes: &[u8]) -> Option<i64> {
    if bytes.len() > 8 {
        return None;
    }
    let mut value: i64 = if bytes.first().is_some_and(|byte| byte & 0x80 != 0) {
        -1
    } else {
        0
    };
    for &byte in bytes {
        value = (value << 8) | i64::from(byte);
    }
    Some(value)
}

/// Whether a cast reinterprets the value's layout — both sides structs whose fields differ in
/// name or order — so paths of field names into it are meaningless.
fn cast_reinterprets(db: &Database, cast: HirId, inner: HirId) -> bool {
    let (Some(cast_type), Some(inner_type)) = (db.hir_type(cast), db.hir_type(inner)) else {
        return false;
    };
    if cast_type == inner_type {
        return false;
    }
    match (
        layout_key(db, cast_type, EXIT_DEPTH, &mut 0),
        layout_key(db, inner_type, EXIT_DEPTH, &mut 0),
    ) {
        (Some(cast_key), Some(inner_key)) => cast_key != inner_key,
        // An opaque type (a function, a generic, …) can hide a different layout: treat the
        // cast as reinterpreting, so paths are cleared rather than trusted.
        _ => true,
    }
}

/// Whether a function is the `unchecked_cast` builtin, which has no source location, rather than one
/// that shadows it.
pub(super) fn is_unchecked_cast(db: &Database, function: &FunctionSymbol) -> bool {
    function
        .name
        .as_ref()
        .is_some_and(|name| name.text() == "unchecked_cast")
        && db.hir_srcloc(function.body).is_none()
}

/// Whether a value of the type can have something in it that's only a condition once it's cast to one:
/// any struct that isn't a variant of the element type already, whose fields are data, and any tuple
/// or list that starts with an atom.
fn hides_condition(db: &Database, ty: TypeId, elements: &[TypeId]) -> bool {
    let mut stack = vec![ty];
    let mut visited = HashSet::new();
    while let Some(ty) = stack.pop() {
        if !visited.insert(ty) {
            continue;
        }
        match db.ty(ty) {
            Type::Ref(inner) => stack.push(*inner),
            Type::Alias(alias) => stack.push(alias.inner),
            Type::Union(union) => stack.extend(union.types.iter().copied()),
            Type::Pair(pair) if may_be_atom(db, pair.first) => return true,
            Type::Pair(pair) => stack.extend([pair.first, pair.rest]),
            Type::Struct(struct_) => {
                if !elements
                    .iter()
                    .any(|&element| is_member(db, element, struct_.semantic, &mut HashSet::new()))
                {
                    return true;
                }
            }
            Type::Atom(_) | Type::Never => {}
            _ => return true,
        }
    }
    false
}

/// Whether a type doesn't say everything that's in a value of it, such as `List<Any>` or the `T` of a
/// generic function. What's in a variant of the element type is data.
fn is_opaque(db: &Database, ty: TypeId, elements: &[TypeId]) -> bool {
    let mut stack = vec![ty];
    let mut visited = HashSet::new();
    while let Some(ty) = stack.pop() {
        if !visited.insert(ty) {
            continue;
        }
        match db.ty(ty) {
            Type::Ref(inner) => stack.push(*inner),
            Type::Alias(alias) => stack.push(alias.inner),
            Type::Union(union) => stack.extend(union.types.iter().copied()),
            Type::Pair(pair) => stack.extend([pair.first, pair.rest]),
            Type::Struct(struct_) => {
                if !elements
                    .iter()
                    .any(|&element| is_member(db, element, struct_.semantic, &mut HashSet::new()))
                {
                    stack.push(struct_.inner);
                }
            }
            Type::Atom(_) | Type::Never => {}
            _ => return true,
        }
    }
    false
}

/// Whether a type has a tuple or a list that starts with an atom, outside of a struct. It can be a
/// condition once it's cast, but it doesn't have a declared type to recognize it by.
fn holds_inline_condition(db: &Database, ty: TypeId) -> bool {
    let mut stack = vec![ty];
    let mut visited = HashSet::new();
    while let Some(ty) = stack.pop() {
        if !visited.insert(ty) {
            continue;
        }
        match db.ty(ty) {
            Type::Ref(inner) => stack.push(*inner),
            Type::Alias(alias) => stack.push(alias.inner),
            Type::Union(union) => stack.extend(union.types.iter().copied()),
            Type::Pair(pair) if may_be_atom(db, pair.first) => return true,
            Type::Pair(pair) => stack.extend([pair.first, pair.rest]),
            _ => {}
        }
    }
    false
}

/// Whether two types are the same one, such as a field's type that's substituted again each time
/// that it's read. False if they're too large to compare, which only treats a value as being cast.
fn same_type(db: &Database, a: TypeId, b: TypeId) -> bool {
    let mut visited = HashSet::new();
    let mut stack = vec![(a, b)];
    while let Some((a, b)) = stack.pop() {
        let (a, b) = (resolved_type(db, a), resolved_type(db, b));
        if a == b || !visited.insert((a, b)) {
            continue;
        }
        if visited.len() > LAYOUT_NODE_CAP {
            return false;
        }
        match (db.ty(a), db.ty(b)) {
            // Which atom it is doesn't matter, since there's no struct in one
            (Type::Atom(_), Type::Atom(_))
            | (Type::Any, Type::Any)
            | (Type::Never, Type::Never) => {}
            (Type::Pair(a), Type::Pair(b)) => {
                stack.extend([(a.first, b.first), (a.rest, b.rest)]);
            }
            (Type::Struct(a), Type::Struct(b)) if a.semantic == b.semantic => {
                stack.push((a.inner, b.inner));
            }
            (Type::Union(a), Type::Union(b)) if a.types.len() == b.types.len() => {
                stack.extend(a.types.iter().copied().zip(b.types.iter().copied()));
            }
            _ => return false,
        }
    }
    true
}

/// Whether two types are the same declared struct, whatever its generic arguments are and however
/// its fields' types were allocated.
fn is_same_struct(db: &Database, a: TypeId, b: TypeId) -> bool {
    match (declared_struct(db, a), declared_struct(db, b)) {
        (Some(a), Some(b)) => a == b,
        _ => false,
    }
}

/// The struct that a type is declared as, looking through references, aliases and what a generic
/// struct or alias is applied to.
fn declared_struct(db: &Database, ty: TypeId) -> Option<TypeId> {
    let mut current = ty;
    let mut visited = HashSet::new();
    while visited.insert(current) {
        match db.ty(current) {
            Type::Ref(inner) => current = *inner,
            Type::Alias(alias) => current = alias.inner,
            Type::Apply(apply) => current = apply.inner,
            Type::Struct(struct_) => return Some(struct_.semantic),
            _ => return None,
        }
    }
    None
}

/// Remembers a cast that's walked or looked through. Whether it's to another type.
fn see_cast(db: &Database, casts: &mut Casts, cast: HirId, inner: HirId) -> bool {
    match (db.hir_type(cast), db.hir_type(inner)) {
        (Some(to), Some(from)) if to != from => {
            casts.insert((to, Vec::new(), from));
            true
        }
        _ => false,
    }
}

/// The most types a layout key looks at, past which the rest are opaque.
const LAYOUT_NODE_CAP: usize = 1024;

/// A type without the references and aliases around it.
fn resolved_type(db: &Database, ty: TypeId) -> TypeId {
    let mut current = ty;
    let mut visited = HashSet::new();
    while visited.insert(current) {
        match db.ty(current) {
            Type::Ref(inner) => current = *inner,
            Type::Alias(alias) => current = alias.inner,
            _ => break,
        }
    }
    current
}

/// A canonical key for a type's layout: the name of every field with the path it's read from and
/// its own layout, recursively, with enum discriminants' values — two types with the same key lay
/// their values out identically, so field-name paths mean the same thing on both sides of a cast
/// between them. `None` for types whose layout can't be determined.
fn layout_key(db: &Database, ty: TypeId, depth: usize, nodes: &mut usize) -> Option<String> {
    *nodes += 1;
    if depth == 0 || *nodes > LAYOUT_NODE_CAP {
        return None;
    }
    match db.ty(resolved_type(db, ty)) {
        Type::Atom(atom) => Some(match &atom.restriction {
            Some(AtomRestriction::Value(bytes)) => format!("a{}", hex(bytes)),
            _ => "a".to_string(),
        }),
        Type::Any => Some("any".to_string()),
        Type::Never => Some("never".to_string()),
        Type::Union(union) => {
            let mut parts: Vec<String> = union
                .types
                .iter()
                .map(|&member| {
                    layout_key(db, member, depth - 1, nodes).unwrap_or_else(|| opaque_key(member))
                })
                .collect();
            parts.sort();
            Some(format!("u[{}]", parts.join(",")))
        }
        Type::Pair(pair) => {
            let first = layout_key(db, pair.first, depth - 1, nodes)?;
            let rest = layout_key(db, pair.rest, depth - 1, nodes)?;
            Some(format!("p({first},{rest})"))
        }
        // What a function takes and returns is read by the names on its own side of a cast
        Type::Function(function) if function.generics.is_empty() => {
            let mut key = String::from("f[");
            for param in &function.params {
                let param = layout_key(db, param.ty, depth - 1, nodes)
                    .unwrap_or_else(|| opaque_key(param.ty));
                key += &[&param, ","].concat();
            }
            let ret = layout_key(db, function.ret, depth - 1, nodes)
                .unwrap_or_else(|| opaque_key(function.ret));
            Some(format!("{key}{}]{ret}", function.nil_terminated))
        }
        Type::Struct(struct_) => {
            let shape = struct_.shape();
            let mut key = String::from("s[");
            let mut parts = vec![(&shape, struct_.inner, String::new())];
            while let Some((part, ty, path)) = parts.pop() {
                match part {
                    FieldShape::Nil => {}
                    FieldShape::Field(index) => {
                        let name = &struct_.fields[*index];
                        let field = match layout_key(db, ty, depth - 1, nodes) {
                            Some(field) => field,
                            // The discriminant's value is part of the layout: two variants with
                            // the same fields but different opcodes lay out differently on chain
                            None if name == DISCRIMINANT_FIELD => return None,
                            None => opaque_key(ty),
                        };
                        key += &[name.as_str(), "@", &path, ":", &field, ","].concat();
                    }
                    FieldShape::Pair(first, rest) => {
                        // Narrowed to a union on the way to the field
                        let Type::Pair(pair) = db.ty(resolved_type(db, ty)) else {
                            return None;
                        };
                        parts.push((rest, pair.rest, format!("{path}r")));
                        parts.push((first, pair.first, format!("{path}f")));
                    }
                }
            }
            key.push(']');
            Some(key)
        }
        _ => None,
    }
}

/// The key of a type whose layout can't be determined, which only matches the same type: two of
/// them can hide different field names.
fn opaque_key(ty: TypeId) -> String {
    format!("?{}", ty.index())
}

/// The lowercase hex of bytes, for layout keys.
fn hex(bytes: &[u8]) -> String {
    use std::fmt::Write as _;
    bytes.iter().fold(String::new(), |mut out, byte| {
        let _ = write!(out, "{byte:02x}");
        out
    })
}

/// How many nodes `Walker::writes_struct` looks at for one node.
const WRITTEN_STEPS: usize = 4096;

/// Whether the compiler evaluated the const expression, so that what it's written as is never run
/// when the coin is spent. A program with an error has no results. One that the compiler generated
/// for an index and couldn't evaluate has itself as the result, and is run as it's written.
fn is_evaluated(expression: &ConstExpr) -> bool {
    expression
        .result
        .is_some_and(|result| result != expression.value)
}

/// The body of a block that nothing leaves early, which the block has the value of. A block whose
/// statements can return a value is not the same value as its body: the returned value may
/// differ. An `if` that only raises (assert-style) doesn't return, so it's looked through.
fn unleft_body(db: &Database, block: &Block) -> Option<HirId> {
    let leaves = block
        .reachable_statements()
        .iter()
        .any(|statement| match statement {
            Statement::Return(..) => true,
            Statement::If(s) => control_may_return(db, s.then),
            Statement::Control(s) => s.may_return,
            _ => false,
        });
    if leaves {
        return None;
    }
    block.reachable_body()
}

/// What a const expression is written as, for a read of a part of it: the value of its block,
/// through the blocks that nothing leaves early.
fn const_written(db: &Database, expression: &ConstExpr) -> HirId {
    let mut hir = expression.value;
    for _ in 0..EXIT_DEPTH {
        match db.hir(hir) {
            Hir::Block(block) => match unleft_body(db, block) {
                Some(body) => hir = body,
                None => break,
            },
            _ => break,
        }
    }
    hir
}

/// How many nodes one `always_raises` looks at.
const RAISE_STEPS: usize = 4096;

/// Whether every path through the node ends in a `raise`, so nothing it builds is output.
/// Conservative: only clear cases are recognized, and the search is limited in depth and in steps.
fn always_raises(db: &Database, hir: HirId, depth: usize) -> bool {
    let mut steps = RAISE_STEPS;
    raises(db, hir, depth, &mut steps)
}

fn raises(db: &Database, hir: HirId, depth: usize, steps: &mut usize) -> bool {
    if depth == 0 {
        return false;
    }
    let Some(left) = steps.checked_sub(1) else {
        return false;
    };
    *steps = left;
    // A branch that can return outputs what it returns, so it is not raising — marking it
    // raising would drop its uses and hide real findings.
    if returns_value(db, hir, depth, steps) {
        return false;
    }
    match db.hir(hir) {
        Hir::Block(block) => {
            // The statements fall through to the body, so it raises if the body does
            if let Some(body) = block.reachable_body() {
                return raises(db, body, depth - 1, steps);
            }
            match block.reachable_statements().last() {
                Some(Statement::Raise(..)) => true,
                // What it would return always raises (see `returns_value`)
                Some(Statement::Return(value, _)) => raises(db, *value, depth - 1, steps),
                Some(Statement::Control(statement)) => {
                    statement.fallthroughs == 0 && raises(db, statement.hir, depth - 1, steps)
                }
                _ => false,
            }
        }
        Hir::If(_, then, else_, _) => {
            raises(db, *then, depth - 1, steps) && raises(db, *else_, depth - 1, steps)
        }
        // A call of a function that's named where it's called, and whose body always raises:
        // a helper that only fails (`fn refuse() -> Condition { raise "no"; }`). A `return` in
        // the body leaves that function with a value, which the check above sees for it.
        Hir::FunctionCall(call) => {
            let mut callee = call.function;
            while let Hir::Cast(inner) = db.hir(callee) {
                callee = *inner;
            }
            match db.hir(callee) {
                Hir::Reference(symbol) => match db.symbol(*symbol) {
                    Symbol::Function(function) => raises(db, function.body, depth - 1, steps),
                    _ => false,
                },
                _ => false,
            }
        }
        _ => false,
    }
}

/// Whether a branch can return a value from the function that it's in: what `control_may_return`
/// says, except that a `return` of what always raises (`return refuse();`) returns nothing, since
/// the value is evaluated first. Where the depth or the steps of `raises` run out, it returns.
fn returns_value(db: &Database, hir: HirId, depth: usize, steps: &mut usize) -> bool {
    match db.hir(hir) {
        Hir::If(_, then, else_, _) => {
            returns_value(db, *then, depth, steps) || returns_value(db, *else_, depth, steps)
        }
        Hir::Block(block) => {
            for statement in &block.statements {
                let returns = match statement {
                    Statement::Return(value, _) => !raises(db, *value, depth - 1, steps),
                    Statement::If(statement) => returns_value(db, statement.then, depth, steps),
                    Statement::Control(statement) => {
                        statement.may_return && returns_value(db, statement.hir, depth, steps)
                    }
                    _ => false,
                };
                if returns {
                    return true;
                }
            }
            block
                .body
                .is_some_and(|body| returns_value(db, body, depth, steps))
        }
        _ => false,
    }
}

/// A field of a struct initializer in output position, with the taint of its value. Classified
/// once the walk is done, since that needs the types arena mutably.
#[allow(clippy::struct_excessive_bools)] // each flag is a distinct path property
/// One enclosing recursive cut whose argument walk a `from_cut` candidate was found in. A
/// candidate found in nested cuts records every level: the signature must survive each
/// callee's handling of the argument it flows through (see `from_cut_binding_counts`).
#[derive(Clone)]
struct CutLevel {
    /// The callee parameter the argument maps to.
    arg_param: Option<SymbolId>,
    /// The region the cut call was walked in.
    region: usize,
    /// Whether the cut is a compiler-generated loop's own recursion (induction applies).
    is_loop: bool,
    /// The region the callee's active body walk is rooted in: scopes the exit check. None
    /// when the cut fires outside any body walk of the callee — the exit check fails closed.
    body_root: Option<usize>,
    /// The fresh region the argument was walked in: scopes the forwarding check.
    arg_region: usize,
}

#[allow(clippy::struct_excessive_bools)] // each flag is a distinct walk property
struct Candidate {
    /// The struct initializer node.
    hir: HirId,
    /// The field's name, or `(spread)` for the struct's tail.
    field: String,
    /// The field's value, which the srcloc falls back to.
    field_hir: HirId,
    taint: Taint,
    /// The value comes from somewhere the analysis can't see (an opaque call, a recursive cut):
    /// reported as a use where it flows, never treated as binding, and makes a key untrusted.
    unknown: bool,
    /// Whether the struct was reached through a cast to another type (see `Walker::in_cast`).
    in_cast: bool,
    /// The region the field is constructed in.
    region: usize,
    /// Whether the walk reached the struct through output structure. The fallback that walks a
    /// whole base when a field can't be resolved may look inside more than is output, so
    /// candidates found there are uses only, never bindings.
    structure: bool,
    /// Whether the walk reached this struct through a recursive call's arguments. Such
    /// candidates are examined so a signature among the arguments can cover the cut itself,
    /// but their bindings never cover ordinary uses (the callee may discard its arguments) and
    /// their uses are not reported (the cut finding already covers them).
    from_cut: bool,
    /// Whether the walk reached this struct through a parameter's argument walk (a parameter
    /// in output position is walked to the argument it was called with). Such a binding says
    /// nothing about a loop's base case, where the parameter holds the accumulated value
    /// rather than the call's argument, so it is kept out of the guaranteed-once extension
    /// (see `must_of`).
    via_arg: bool,
    /// The parameters of the loops whose lists it was reached through (see `Walker::projections`).
    projections: Vec<SymbolId>,
    /// Where it is in the structs and pairs around it (see `Walker::positions`).
    positions: Vec<Position>,
    /// The enclosing recursive cuts whose argument walks this candidate was found in,
    /// outermost first (see `from_cut_binding_counts`).
    cut_stack: Vec<CutLevel>,
    /// The struct initializers enclosing this one, outermost first, each with whether it was
    /// walked in list-item position. An item that is a pair is read on chain as one condition
    /// whose opcode is its first element, so a struct that isn't a condition holds its fields
    /// as data (see `binding_allowed`).
    enclosing: Vec<(HirId, bool)>,
    /// Where to report the finding when the struct has no location in user code: the nearest user
    /// code walked, such as the call site that reached the standard library, so the warning lands
    /// where the user can see it and `#[allow]` can silence it (see `Walker::fallback_srcloc`).
    fallback_srcloc: Option<SrcLoc>,
}

/// A candidate's role once its struct is classified.
#[derive(Clone, Copy)]
enum Role {
    /// A binding entry: signs or pins its flows, in its region.
    Bound,
    /// A malleable use, unless a binding covers it on every path.
    Use,
    /// Neither: deferred conditions, non-structural assertion fields, non-conditions.
    Dropped,
}

/// A malleable use before the bound set is applied.
struct Finding {
    parameter: SymbolId,
    path: Vec<String>,
    condition: String,
    field: String,
    /// The condition's struct initializer, which the srcloc is read from.
    hir: HirId,
    field_hir: HirId,
    /// A location remembered where the finding arose, for findings whose own nodes are
    /// synthesized and have no source location (an unexamined recursive call of a `for` loop).
    srcloc: Option<SrcLoc>,
    /// The user-code call site to report at, for a finding whose struct is built inside
    /// standard-library code.
    fallback_srcloc: Option<SrcLoc>,
}

/// Solution data passed to a recursive call that was cut where the function was already being
/// walked: deeper iterations aren't examined, so the data is reported as reaching the output
/// unexamined.
struct Unexamined {
    parameter: SymbolId,
    path: Vec<String>,
    /// The recursive call site, which the srcloc is read from.
    hir: HirId,
    /// The nearest user code walked when the call was cut, for a synthesized call site that
    /// has no source location of its own.
    srcloc: Option<SrcLoc>,
    /// For a compiler-generated loop's own recursive call, the loop body's region: the body
    /// re-executes for every iteration, so its bindings cover every depth (see `loop_covered`).
    loop_root: Option<usize>,
    /// The loop root of the taint entry (see `Entry::loop_root`).
    entry_root: RootStack,
    /// The callee's name, reported as the condition.
    callee: String,
    region: usize,
}

/// What a memoized value depends on (see `Walker::memo`).
type MemoKey = (HirId, usize, u64, Option<Vec<SymbolId>>, usize);
type FrameKey = (HirId, usize, u64, Option<Vec<SymbolId>>, SymbolId, usize);

/// A function that's a value somewhere: the node that it's written as, the environment that
/// it's written in, and whether it's in what a call is given (see `Walker::functions_given`).
type GivenFunction = (HirId, Vec<Rc<Frame>>, bool);

/// A walk of one field of what a call returns (see `Walker::field_regions`).
type FieldWalk = (HirId, Option<usize>, usize);

/// The field read from a node that's the base of a field access.
struct CutField {
    name: String,
    /// Whether it's read through a cast to another layout, where a field of the same name is
    /// another part.
    is_elsewhere: bool,
    /// All of the fields, outermost access first, if what's read is output whole.
    whole: Option<Vec<String>>,
}

impl CutField {
    /// The field that's read from a node, for a node that's what its value is: a branch of an
    /// `if`, what a block returns, or the body of the function that a call runs. That's as far
    /// as it's known which field of a recursion's result a read is of, which says whether the
    /// other fields have to be walked too; what's read through anything else, such as a
    /// parameter, is taken for another field. Where the read is output isn't followed there
    /// (`whole`), as before.
    fn of_value(field: Option<&Self>) -> Option<Self> {
        field.map(|field| Self {
            name: field.name.clone(),
            is_elsewhere: field.is_elsewhere,
            whole: None,
        })
    }
}

/// How much of what a run of a function returned a value is, as far as it's written: what a
/// function that can be the callee of a call that isn't followed returns on each of its paths, or
/// what such a call returns (see `Walker::forwards`).
#[derive(Clone, Copy, PartialEq, Eq)]
enum Forwards {
    /// Nothing of it: no call that's evaluated for the value can run the function.
    Nothing,
    /// All of it as it is, wherever it's any of it: the result of a call of the function, or of
    /// one that returns that in turn.
    Whole,
    /// All of it, as items of a list that it's spread into: `[note, ...go(rest)]` has every
    /// condition that the call returned, after something else, and `[...go(first),
    /// ...each(rest)]` has what several calls returned, one after the other.
    Moved,
    /// Anything else: a part of it, something that it's a part of, or what isn't known.
    Part,
}

impl Forwards {
    fn join(self, other: Self) -> Self {
        match (self, other) {
            (Self::Part, _) | (_, Self::Part) => Self::Part,
            (Self::Moved, _) | (_, Self::Moved) => Self::Moved,
            (Self::Whole, _) | (_, Self::Whole) => Self::Whole,
            _ => Self::Nothing,
        }
    }
}

/// Where a value is in the struct or pair that's built around it.
#[derive(Debug, Clone)]
enum Position {
    Field(String),
    /// The rest of a pair, which can be the rest of a list.
    Rest,
    /// Somewhere else than its fields say: later in a list, after what's spread or what a loop adds
    /// before it, or in a value that's cast to another layout.
    Elsewhere,
    /// The tail of a struct that's updated, which has the fields that aren't written before it.
    Tail(Vec<String>),
}

impl Position {
    fn name(&self) -> &str {
        match self {
            Self::Field(name) => name,
            Self::Rest => "rest",
            Self::Elsewhere => "{elsewhere}",
            Self::Tail(_) => "{rest}",
        }
    }

    /// Whether what's at the other position is a part of what's at this one.
    fn covers(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::Elsewhere, _) | (_, Self::Elsewhere) => false,
            (Self::Tail(written), Self::Tail(others)) => {
                written.iter().all(|name| others.contains(name))
            }
            (Self::Tail(written), _) => !written.iter().any(|name| name == other.name()),
            (_, Self::Tail(_)) => false,
            _ => self.name() == other.name(),
        }
    }
}

/// A compiler-generated loop whose body is being walked.
struct LoopBody {
    symbol: SymbolId,
    region: usize,
    /// The field of its result that's walked, if it's only one of them.
    field: Option<Position>,
    /// How many candidates, records of struct fields, reads, projections and positions there
    /// were before it.
    candidates: usize,
    asserted: usize,
    reads: usize,
    projections: usize,
    positions: usize,
    /// How many calls the walk was inside of (see `Walker::sites`).
    sites: usize,
    in_list_item: bool,
    /// Whether the loop lists the results of its iterations.
    is_map: bool,
}

impl LoopBody {
    /// Where a value in the loop's body is in the loop's result.
    fn path(&self, positions: &[Position]) -> Vec<Position> {
        let inner = positions.get(self.positions..).unwrap_or_default();
        self.field.iter().chain(inner).cloned().collect()
    }
}

/// A loop's body reading the result of the iteration before.
struct LoopRead {
    symbol: SymbolId,
    region: usize,
    /// Which part of the iteration's own result it's output as, if it's the same part of the one
    /// before. Otherwise it's only a part of it, such as `acc.rest`, or somewhere else.
    path: Option<Vec<Position>>,
    /// Whether something is added before it, which moves it to a later part of a list.
    is_moved: bool,
    /// Where it is (see `Walker::positions`).
    positions: Vec<Position>,
    /// Which call's result it is: the call that's cut or that isn't followed, and the calls that
    /// the walk went into from the function's body to get to it (see `Walker::sites`). A `for`
    /// loop has one call of itself, but a function that's written out can call itself more than
    /// once, and keeping what one of those calls returned says nothing about the others (see
    /// `Walker::read_groups`).
    call: (HirId, Vec<HirId>),
    /// The first of those calls, or the call itself: the one that's written in the function's
    /// own code. `None` if it's none that a read can be of (see `Walker::read_other_fields`).
    site: Option<HirId>,
    /// Whether it isn't a read by what's walked, but says that the other fields of the struct
    /// that's returned output something of what the call at `site` returned (see
    /// `Walker::read_other_fields`).
    is_other: bool,
}

/// One path's worth of solution data in a value that's one of several depending on the path.
/// A value carries one alternative per path, so a bound value on one path doesn't silence an
/// unbound one on another (see the module docs, "Assertions about other spends").
#[derive(Clone, Default, PartialEq)]
#[allow(clippy::struct_excessive_bools)] // each flag is a distinct path property
struct Alternative {
    taint: Taint,
    curried: bool,
    /// What the value is on this path, for `unchecked_recreate`: see the fields of `Value` with
    /// the same names. The merged flags of a value say what holds on every path (`bare`, `vouched`,
    /// `pure`) or on some path (`opaque`, `direct`), which isn't enough to judge one path.
    bare: bool,
    vouched: bool,
    pure: bool,
    opaque: bool,
    direct: bool,
    computed: bool,
    /// Whether, on this path, the value is read from one that's built from a `#[curried]` value
    /// along with solution data, where the parts can't be told apart: it may be the curried
    /// part. `curried` is unset for such a read, since a curried sibling vouches for nothing,
    /// which is the safe side for an anchor. For recognizing the coin's own puzzle hash the safe
    /// side is the other one, so this is kept next to it. Whether the part may be one that's
    /// computed from a curried value is `computed`, as for a path that's curried: if the value
    /// only holds curried values as they are, what's read from it is a destination, until
    /// something is computed from it in turn. Only alternatives have it.
    reads_curried: bool,
    /// The solution data on this path that the value isn't known to hold: a part of it, or
    /// nothing of it (see `Value::inexact`). Kept by entry, since what's computed from such a
    /// value and from another one does hold the other one's: asserting `change + total(payments)`
    /// asserts `change`, whatever the recursion in `total` gives for the rest of the list.
    inexact: Taint,
}

impl Alternative {
    /// Whether everything that the value holds from the solution on this path came out of a call
    /// that can't be seen into, so it's the callee's to choose.
    fn chosen_elsewhere(&self) -> bool {
        self.opaque && !self.direct
    }

    /// Whether the value isn't known to hold the entry on this path (see `inexact`): it's one
    /// that's marked, or a part of one.
    fn is_inexact(&self, entry: &Entry) -> bool {
        self.inexact.iter().any(|marked| {
            marked.parameter == entry.parameter && is_prefix(&marked.path, &entry.path)
        })
    }

    /// None of the solution data on this path is known to be held.
    fn set_inexact(&mut self) {
        self.inexact.clone_from(&self.taint);
    }

    /// Whether the value is known to hold what the entry names on this path: it has the entry,
    /// or all of what the entry is a part of, and that isn't marked.
    fn holds(&self, entry: &Entry) -> bool {
        self.taint.iter().any(|held| {
            held.parameter == entry.parameter
                && held.loop_root == entry.loop_root
                && is_prefix(&held.path, &entry.path)
                && !self.is_inexact(held)
        })
    }
}

/// What a part of an assertion's first argument is built from.
#[derive(Clone, Default)]
struct Part {
    taint: Taint,
    /// Whether it derives from a `#[curried]` parameter of the entrypoint.
    curried: bool,
    /// The path-separated alternatives: one per path the value can take. A part is reported
    /// when any alternative holds solution data that isn't curried or pinned.
    alternatives: Vec<Alternative>,
}

/// A node that's a value on one path, the environment it's written in, and whether it's what's
/// hashed into the value rather than the value itself (or, for `Find::CoinId`, whether the value
/// is a `coinid`).
type HashedPath = (HirId, Vec<Rc<Frame>>, bool);

/// A function that a call's callee can be, and the environment that it's written in.
type Callee = (SymbolId, FunctionSymbol, Vec<Rc<Frame>>);

/// A node that `Walker::visible_callees` is still to look at: the environment it's written in,
/// the fields that are still to be read from its value (the first one to read last), and how
/// many more steps the path to it may take.
type CalleePath = (HirId, Vec<Rc<Frame>>, Vec<String>, usize);

/// What `Walker::visible_callees` looks at once: a node, the innermost frame of the environment
/// that it's written in, and the fields that are still to be read from its value.
type CalleeKey = (HirId, Option<usize>, Vec<String>);

/// What `Walker::paths_of` looks for.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Find {
    /// What a `sha256` hashes.
    Hash,
    /// A concatenation.
    Concat,
    /// A `coinid`.
    CoinId,
}

impl Part {
    /// Adds what the part is on another path.
    fn add_path(&mut self, taint: Taint, curried: bool, alternatives: Vec<Alternative>) {
        if alternatives.is_empty() && !taint.is_empty() {
            self.alternatives.push(Alternative {
                taint: taint.clone(),
                curried,
                ..Alternative::default()
            });
        } else {
            self.alternatives.extend(alternatives);
        }
        self.taint.extend(taint);
        self.curried |= curried;
    }
}

/// Whether the function is the standard library's `tree_hash`, not one that shadows it.
pub(super) fn is_std_tree_hash(db: &Database, function: &FunctionSymbol) -> bool {
    function
        .name
        .as_ref()
        .is_some_and(|name| name.text() == "tree_hash")
        && db
            .hir_srcloc(function.body)
            .is_some_and(|srcloc| matches!(srcloc.source.kind, SourceKind::Std(_)))
}

/// The values of every `return` statement in the block or `if`.
fn returned_values(db: &Database, hir: HirId, values: &mut Vec<HirId>) {
    match db.hir(hir) {
        Hir::Block(block) => {
            for statement in block.reachable_statements() {
                match statement {
                    Statement::Return(value, _) => values.push(*value),
                    Statement::If(statement) => returned_values(db, statement.then, values),
                    Statement::Control(statement) => returned_values(db, statement.hir, values),
                    _ => {}
                }
            }
        }
        Hir::If(_, then, else_, _) => {
            returned_values(db, *then, values);
            returned_values(db, *else_, values);
        }
        _ => {}
    }
}

/// The puzzle hash and the amount of a coin id that's written as a `coinid` on every path: what
/// each is on each path of each `coinid`, and whether the amount comes from somewhere the analysis
/// can't see.
struct Coin {
    /// What the parent is on each path, for whether the puzzle checks where its coin comes from.
    parent: Vec<Alternative>,
    puzzle: Vec<Alternative>,
    amount: Vec<Alternative>,
    unknown_amount: bool,
    /// Which value the amount is, if every `coinid` is given the same one (see
    /// `Walker::identity`).
    amount_identity: Option<u64>,
}

/// The names of the records for the parts of a spread field that are laid out where a condition's
/// first and second arguments are read.
const ARGUMENT_INSIDE: [&str; 2] = ["(argument 1)", "(argument 2)"];

/// A field of a struct initializer in output position, whatever its value: if the struct turns
/// out to be an assertion about another spend, this is what it asserts. Classified once the walk
/// is done, like the candidates.
#[allow(clippy::struct_excessive_bools)] // each flag is a distinct walk property
struct Asserted {
    /// The struct initializer node.
    hir: HirId,
    /// The field's name, or `(spread)` for the struct's tail.
    field: String,
    whole: Part,
    /// The announcer and the message, if the value is written as a hash of the two (see
    /// `Walker::preimage_parts`).
    parts: Option<[Part; 2]>,
    /// The index of the first record of the struct that it's a field of: the records of one walk
    /// of a struct share it, and another walk of the same struct, such as through a helper that's
    /// called twice, has another.
    instance: usize,
    /// What the value is on each path, for `unchecked_recreate` (see `Value::paths`): never empty.
    paths: Vec<Alternative>,
    /// Whether the value comes from somewhere the analysis can't see (see `Value::unknown`).
    unknown: bool,
    /// The puzzle hash and the amount, if the value is written as a `coinid` on every path (see
    /// `Walker::coin_parts`).
    coin: Option<Coin>,
    /// Which value the field is, for a field that's laid out where the opcode reads its first
    /// argument (see `Walker::identity`): what an `AssertMyAmount` asserts.
    identity: Option<u64>,
    /// The functions whose parameters that value is read from, however it's chosen: a loop's
    /// item, a helper's argument, what an `if` on one of them picks. `None` if it isn't known,
    /// which is so for every record without an identity (see `Walker::identity_reads`).
    reads: Option<Vec<SymbolId>>,
    /// The values that the field is built from whichever path it takes, for a field that's laid
    /// out where the opcode reads its second argument (see `Walker::built_from`): what the
    /// amount of a `CreateCoin` is computed from.
    built_from: Vec<u64>,
    /// Whether the record isn't a field that's written in the initializer: a field that a struct
    /// update takes from the value that it updates, or the part of a spread field that's laid out
    /// where an argument is read (`ARGUMENT_INSIDE`). Only `unchecked_recreate` reads these.
    synthetic: bool,
    /// Unset once a fold, or a function that calls itself, that the struct is built in may not
    /// output it: a later iteration can drop what an earlier one built, so an assertion of the
    /// coin's amount there may not be output along with the coins that are kept (see
    /// `Walker::drop_unkept_assertions`). Only
    /// `unchecked_recreate` reads it, and only for what ties an amount: a pin that may be
    /// dropped can still be output.
    kept: bool,
    /// See `Candidate::projections` and `Candidate::positions`.
    projections: Vec<SymbolId>,
    positions: Vec<Position>,
    /// See `Candidate::structure`, `Candidate::from_cut` and `Candidate::via_arg`.
    structure: bool,
    from_cut: bool,
    via_arg: bool,
    /// Whether the struct is in what a call is given whose body isn't walked for it: a callee
    /// that can't be seen into, or a recursive call that's cut. The callee can read a field out
    /// of a struct that it's given and output that, so a struct there that isn't a condition
    /// doesn't hold its fields as data, even where the call itself is an item of a list (see
    /// `Candidate::enclosing`). Which fields the callee reads isn't known, so each is examined.
    given: bool,
    region: usize,
    /// See `Candidate::enclosing`.
    enclosing: Vec<(HirId, bool)>,
    fallback_srcloc: Option<SrcLoc>,
}

#[allow(clippy::struct_excessive_bools)] // each flag is a distinct path property
struct Walker<'a> {
    db: &'a Database,
    /// The function that's analysed. Its body is walked without a call, so its parameters hold
    /// the solution and what's curried, with no frame.
    entrypoint: SymbolId,
    /// The entrypoint's parameters that are marked `#[curried]`.
    curried: &'a HashSet<SymbolId>,
    /// The first arguments of the assertions about other spends (see `Asserted`).
    asserted: Vec<Asserted>,
    /// What the output position being walked holds, from the entrypoint's return type down.
    shape: Rc<Shape>,
    sources: &'a HashSet<SymbolId>,
    /// The functions on the current call stack, whose recursive calls are cut.
    visiting: HashSet<SymbolId>,
    /// The loops whose bodies are being evaluated once more for the solution data their results
    /// capture (see `captured_by_loop`).
    unrolling: HashSet<SymbolId>,
    /// The loops whose bodies are being walked once more, whole, since only one field of the
    /// result was walked and an iteration can move another one into it.
    rewalking: HashSet<SymbolId>,
    /// The loops being walked for one field of their result only, the field, and the environment
    /// that the body is walked in.
    loop_fields: Vec<(SymbolId, String, Vec<Rc<Frame>>)>,
    /// The regions that a field of a call's result was walked in, by the call, the innermost
    /// frame of the environment that it's written in, and the region that the field was read
    /// in: the region of the callee's body and the one of each return path (the body's own if
    /// there's one path). Another field of the same result that's read in the same region is
    /// walked in those (see the `FieldAccess` arm).
    field_regions: HashMap<FieldWalk, (usize, Vec<usize>)>,
    /// The field read from the node being walked, when it's the base of a field access.
    cut_field: Option<CutField>,
    /// The parameters of the loops whose items, or the rest of whose lists, are being walked. The
    /// whole list is walked for them, but a fold can output only some of its items.
    projections: Vec<SymbolId>,
    /// The fields of the structs and pairs being walked, outermost first.
    positions: Vec<Position>,
    /// The results of loops that their own bodies read, so far (see `LoopRead`).
    loop_reads: Vec<LoopRead>,
    /// The calls whose callees' bodies the walk is inside of, outermost first, loops left out.
    /// While an argument is walked for a parameter, only the ones that the call it's an argument
    /// of is inside of: the argument is evaluated there, not in the callee's body. Together with
    /// the call that's cut, they say which call of a function a read of its result is of.
    sites: Vec<HirId>,
    /// Every cast walked or looked through so far (see `cast_conditions`).
    casts: Casts,
    /// The types that the value being walked is read as, by the nodes it was reached through: a
    /// value is read as another type without a cast around it when it's passed to `unchecked_cast`,
    /// which is a call, or narrowed to a member of a union (see `Walker::see_type`). What's inside of
    /// a value is read as a part of the types that the whole value is (see `Walker::read_part`).
    read_as: Vec<ReadAs>,
    /// Memoized comparisons of two types (see `Walker::is_same_type`).
    same_types: HashMap<(TypeId, TypeId), bool>,
    /// Memoized types that a cast can turn a struct of into a condition (see `hides_condition`).
    hides_condition: HashMap<TypeId, bool>,
    /// Memoized types that don't say what's in them (see `is_opaque`).
    opaque: HashMap<TypeId, bool>,
    /// The types that the entrypoint's return type has conditions of.
    elements: &'a [TypeId],
    /// Whether the node being walked is inside of a cast to another type, where any struct can be
    /// one that's cast to a condition.
    in_cast: bool,
    /// Whether a struct can be output through a cast that isn't around it in the walk: a loop's body
    /// is only walked once, so what one iteration casts can be built by the iteration before, and
    /// a field access or a call is followed through the casts of what it's on. Structs are then
    /// examined by their type alone, like conditions are.
    casts_lost: bool,
    /// Where the values that are read from the parameters are laid out (see `Positions`).
    positions_of: Positions,
    regions: Vec<Region>,
    candidates: Vec<Candidate>,
    /// The struct initializers the walk is currently inside, outermost first, each with
    /// whether it was walked in list-item position.
    enclosing: Vec<(HirId, bool)>,
    /// Solution data passed to recursive calls that were cut.
    unexamined: Vec<Unexamined>,
    /// The source location of the most recent user-code node walked in the output walk,
    /// remembered so a finding whose own node is synthesized (a `for` loop's recursive call)
    /// can still be reported rather than dropped for want of a location.
    last_srcloc: Option<SrcLoc>,
    /// The functions whose recursive calls were cut while walking a loop body's branch, so the
    /// loop's own `if` can tell its recursing branch from its base case (see the `If` arm). Which
    /// function it was matters: the branch may hold another loop, whose cut says nothing about
    /// whether this loop's result is output.
    cut_fired: HashSet<SymbolId>,
    /// Whether the walk is inside a recursive call's arguments (see `Candidate::from_cut`).
    in_cut_args: bool,
    /// Whether the walk is inside the arguments of a call whose callee can't be seen into (see
    /// `Asserted::given`).
    in_unseen_args: bool,
    /// Whether the walk is inside of what a const expression is written as, once the compiler has
    /// evaluated it: everything that's read there is a constant, in the callees that it runs too.
    /// So a value there holds nothing from the solution and nothing that's curried, whatever it
    /// is computed by (see `value_of`), and nothing there is passed through from the solution or
    /// from a callee that can't be seen into (see `passes_whole`). The walk only looks for the
    /// conditions that are written there.
    in_const: bool,
    /// What `writes_struct` found for a node, and for the frame that it's read in if what a
    /// parameter holds was looked at.
    writes_struct: HashMap<(HirId, Option<usize>), bool>,
    /// Whether the walk is inside of what a recursive call of a function is given that's cut,
    /// where that's a value that the body builds, not the parameter itself passed on as it is:
    /// the next run of the body has another value in the parameter then, and outputs or drops
    /// what this one put there (see `read_loop`). A fold's own result so far that's read there
    /// isn't known to be kept either, which also stops what the fold's body signs from binding
    /// (see the general limits in the module docs).
    in_built_args: bool,
    /// The functions that each call in the other fields of a returned struct can run before it
    /// gets to one that's written out and being walked, for the fields that `read_other_fields`
    /// is looking at: the same for every function that it asks `calls_reaching` about.
    reaching: HashMap<HirId, HashSet<SymbolId>>,
    /// The parameters that each function outputs something of (see `parameters_output`).
    outputs: HashMap<SymbolId, Option<HashSet<SymbolId>>>,
    /// The compiler-generated loop functions being walked and the region each one's body was
    /// walked in, innermost last. A recursive call is attributed to its callee's active body
    /// region rather than the nearest enclosing loop body: a list tail after a spread loop is
    /// walked inside that loop's base case, so an outer loop's recursion can be walked inside
    /// an inner loop's regions (see `Unexamined::loop_root`).
    loop_bodies: Vec<LoopBody>,
    /// The other functions whose bodies are being walked, innermost last, with the same
    /// bookkeeping: one that calls itself can drop a part of what the call returned, as a fold
    /// can with the result of the iteration before (see `exit_loop`).
    call_bodies: Vec<LoopBody>,
    /// Whether the walk is inside a parameter's argument walk (see `Candidate::via_arg`).
    in_arg_walk: bool,
    /// The recursive-call argument walks in progress, outermost first (see
    /// `Candidate::cut_stack`).
    cut_stack: Vec<CutLevel>,
    /// The function body walks in progress and the region each body is walked in, outermost
    /// first: a cut records its callee's body region so the from-cut check can scope the
    /// callee's exit paths (see `from_cut_binding_counts`).
    body_stack: Vec<(SymbolId, usize)>,
    /// The parameters referenced in output position in each region, so a `from_cut` binding can
    /// check whether the callee outputs the argument its signature came in on.
    referenced_params: Vec<HashSet<SymbolId>>,
    /// Whether the walk is inside a binding's value, reached through a reference to the
    /// binding. A recursive call reached this way is output only on the paths that reference
    /// the binding, so a loop base case tagged from such a cut is not guaranteed to be in the
    /// output (see `cut_conditional`).
    in_binding_value: bool,
    /// Set when a recursive call is cut while walking a binding's value, an argument walk, or
    /// without output structure: the recursive result reaches the output only conditionally,
    /// so the loop's base case must not be tagged `guaranteed_once` (see the `If` arm).
    cut_conditional: bool,
    /// Whether the walk is inside a list item. The atom-first pair rule (a raw condition
    /// written with its opcode inline) applies only to list items: an entrypoint returning a
    /// tuple keeps its conditions in the tuple's rest, and the lint's model treats conditions
    /// nested anywhere in the return type as output (see `condition_elements`).
    in_list_item: bool,
    /// Memoized values and the loops that were cut in them (see `cut_loops`), by node, innermost
    /// frame, the functions being walked, the loops being unrolled if any were cut, and depth.
    memo: HashMap<MemoKey, (Value, HashSet<SymbolId>)>,
    /// Memoized frames of the calls evaluated, by the same things (see `value_frame`).
    frames: HashMap<FrameKey, (Rc<Frame>, HashSet<SymbolId>)>,
    /// Memoized identities, by node and innermost frame, each with the functions whose
    /// parameters it was read from (see `identity`).
    identities: HashMap<(HirId, usize), (Option<u64>, Vec<SymbolId>)>,
    /// The functions whose parameters the identity being looked for was read from, so far (see
    /// `identity_reads`).
    identity_reads: HashSet<SymbolId>,
    /// Memoized parameters that a loop or a lambda captures (see `captures`).
    captured: HashMap<SymbolId, Rc<Vec<SymbolId>>>,
    /// Memoized sets of what a value is built from, by node, innermost frame and the functions
    /// being walked (see `built_from`), how often the steps cut one short, and the functions
    /// whose bodies it's inside of.
    built: HashMap<(HirId, usize, u64), HashSet<u64>>,
    built_cut: usize,
    building: Vec<SymbolId>,
    /// The loops whose recursive calls were cut while evaluating the current value.
    cut_loops: HashSet<SymbolId>,
    /// The id the next frame gets, so memo keys can name an environment.
    next_frame_id: usize,
    /// Walk and value steps taken so far, against [`STEP_BUDGET`].
    steps: usize,
    /// Whether the step budget ran out: the results may be incomplete, and this is reported
    /// loudly rather than returned silently.
    budget_exceeded: bool,
    /// Values recorded as passed through to the output whole, classified after the walk.
    passed: Vec<Passed>,
    /// How many projections (`first`/`rest`) the walk is inside: a projected part of a value is
    /// not the value output whole.
    projecting: usize,
    /// The bindings and helper parameters that carry a passed-through value to the output, so
    /// the classification can tell whether the puzzle looks at it anywhere else.
    via: Vec<SymbolId>,
    /// The reference nodes at which each symbol is read as a whole value in output structure,
    /// against which `reachable_references` is compared to tell a look-at from an output.
    whole_refs: HashMap<SymbolId, HashSet<HirId>>,
    /// Whether a field access was walked for uses only, since what it reads couldn't be resolved:
    /// what it passes through is found by `reach` instead.
    unresolved: bool,
    /// How many such field accesses the node being walked is what's read from, each reached
    /// through bindings, calls and branches only: `x.inner.condition` is two, down to the
    /// struct that `x` is, and one inside of it. A struct that's found there isn't the item of
    /// the list that the access is: one of its fields is, so a condition in a field is one
    /// that may be output, not the data of an item that isn't a condition (see
    /// `Candidate::enclosing`). Which field isn't known, so each is examined.
    field_base: usize,
    /// How many nodes `reach` has visited, against the step budget.
    reach_steps: usize,
    /// The bindings and parameters that `reach` is following a value through.
    reach_via: Vec<SymbolId>,
    /// The functions that `reach` found a callee to be, with the environment they're written in.
    reach_functions: Vec<(SymbolId, Vec<Rc<Frame>>)>,
    /// Whether `reach` came to something that's neither from the solution nor one of the puzzle's
    /// own functions: a `#[curried]` parameter or an `extern fn`.
    reach_trusted: bool,
    /// The type of the value that `reach` is following, if it's inside of one whose own type holds no
    /// conditions. Whether a cast makes it one is only known after the walk.
    reach_hidden: Option<TypeId>,
}

/// One projection that's still to be applied to a value that `reach` is following.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
struct Step {
    name: String,
    /// False for a projection of a loop's list, which reads another item each iteration: it could
    /// be any of them, and a signature over the first one doesn't cover it.
    exact: bool,
}

/// What a value that `reach` is following is read as.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
enum Reading {
    /// Its own type, which tells whether it holds conditions.
    Own,
    /// Another type, so its own doesn't tell.
    Cast,
    /// A type that's laid out differently, and only a part of that is output. Which part of the
    /// value that is isn't known, so it can be any of them, even a field of a condition.
    Inside,
    /// A single condition, so a list, tuple or struct that the puzzle builds is one it builds.
    Item,
}

/// Something that `reach` found to be output whole.
#[derive(Clone, PartialEq, Eq, Hash)]
enum Reached {
    /// Solution data, or if it's a puzzle, the result of a function from the solution.
    Solution {
        parameter: SymbolId,
        path: Vec<String>,
        puzzle: bool,
        hidden: Option<TypeId>,
    },
    /// The result of a call that can't be seen into, of a function that isn't from the solution,
    /// with the bindings and parameters that carry it.
    Call {
        root: CalleeRoot,
        via: Vec<SymbolId>,
        hidden: Option<TypeId>,
    },
}

/// The nodes that `reach` has already followed, with the frame, the projections and the type that
/// hides them (see `Walker::reach_hidden`).
type ReachVisited = HashSet<(HirId, usize, Vec<Step>, Reading, Option<TypeId>)>;

impl Reached {
    /// The type of the value, if it holds no conditions unless a cast makes it one.
    fn hidden(&self) -> Option<TypeId> {
        match self {
            Reached::Solution { hidden, .. } | Reached::Call { hidden, .. } => *hidden,
        }
    }

    /// Whether the other one is only a part of this one, so that whatever covers this covers it too.
    fn has_part(&self, other: &Self) -> bool {
        match (self, other) {
            (
                Reached::Solution {
                    parameter,
                    path,
                    puzzle,
                    hidden,
                },
                Reached::Solution {
                    parameter: other_parameter,
                    path: other_path,
                    puzzle: other_puzzle,
                    ..
                },
            ) => {
                (parameter, puzzle, hidden) == (other_parameter, other_puzzle, &None)
                    && other_path.len() > path.len()
                    && other_path.starts_with(path)
            }
            _ => false,
        }
    }

    /// The solution data, if it's that.
    fn into_entry(self) -> Option<Entry> {
        match self {
            Reached::Solution {
                parameter, path, ..
            } => Some(Entry {
                parameter,
                path,
                structural: true,
                loop_root: Vec::new(),
            }),
            Reached::Call { .. } => None,
        }
    }
}

/// Whether what's one of two values, depending on the path, is anchored: each path has to be
/// curried or free of solution data. A curried value on one path must not silence an attacker
/// value on another.
fn joined(a: &Value, b: &Value) -> bool {
    (a.curried || a.taint.is_empty())
        && (b.curried || b.taint.is_empty())
        && (a.curried || b.curried)
}

impl Walker<'_> {
    /// The announcer and the message of an announcement id that's written as
    /// `sha256(announcer + message)`: what's hashed first, and everything that's hashed after it.
    /// The hash and the concatenation are looked for through bindings, constants, casts, blocks
    /// without statements that leave them, arguments and visible functions. `None` if the value
    /// isn't written that way, such as one that comes straight from the solution. An `if` that
    /// chooses between two hashes is looked through when one branch raises; otherwise the id is
    /// judged as a whole by the caller.
    fn preimage_parts(&mut self, hir: HirId, env: &Env) -> Option<[Part; 2]> {
        // A deeper depth than CALLEE_DEPTH: the preimage may be built through several helpers.
        const PREIMAGE_DEPTH: usize = 32;
        let mut steps = PREIMAGE_STEPS;
        let ids = self.paths_of(hir, env, PREIMAGE_DEPTH, Find::Hash, &mut steps)?;
        if !ids.iter().any(|(_, _, hashed)| *hashed) {
            return None;
        }
        let mut parts = [Part::default(), Part::default()];
        for (id, id_env, hashed) in ids {
            if !hashed {
                // On this path it's not a visible hash, so it's judged as a whole
                let value = self.value_of(id, &id_env, FIELDS_DEPTH);
                parts[0].add_path(value.taint, value.curried, value.alternatives);
                continue;
            }
            for (operand, operand_env, _) in
                self.paths_of(id, &id_env, PREIMAGE_DEPTH, Find::Concat, &mut steps)?
            {
                let mut leaves = Vec::new();
                self.concat_leaves(operand, &operand_env, PREIMAGE_DEPTH, &mut leaves);
                let mut path = [Part::default(), Part::default()];
                for (index, (leaf, leaf_env)) in leaves.into_iter().enumerate() {
                    let value = self.value_of(leaf, &leaf_env, FIELDS_DEPTH);
                    let part = &mut path[usize::from(index > 0)];
                    part.taint.extend(value.taint);
                    part.curried |= value.curried;
                    // The leaves of a concatenation are all in it, so an anchor in one binds the
                    // others on the same path: every combination of their paths.
                    part.alternatives =
                        combine(std::mem::take(&mut part.alternatives), value.alternatives);
                }
                for (part, path) in parts.iter_mut().zip(path) {
                    part.add_path(path.taint, path.curried, path.alternatives);
                }
            }
        }
        for part in &mut parts {
            cap_alternatives(&mut part.alternatives);
        }
        Some(parts)
    }

    /// The puzzle hash and the amount of a coin id that's written as a `coinid` on every path, for
    /// `unchecked_recreate`. Looked for through what `paths_of` looks through. `None` if a path
    /// isn't one, such as an id that's read from the solution or out of a struct: the id then says
    /// nothing that the puzzle can use about the coin. The paths of each `coinid` are kept apart,
    /// and so are the paths of what it's given: an id that's `coinid(.., amount)` on one path and
    /// `coinid(.., other)` on another asserts neither amount on every path.
    fn coin_parts(&mut self, hir: HirId, env: &Env) -> Option<Coin> {
        const COIN_DEPTH: usize = 32;
        let mut steps = PREIMAGE_STEPS;
        let ids = self.paths_of(hir, env, COIN_DEPTH, Find::CoinId, &mut steps)?;
        if ids.is_empty() {
            return None;
        }
        let mut coin = Coin {
            parent: Vec::new(),
            puzzle: Vec::new(),
            amount: Vec::new(),
            unknown_amount: false,
            amount_identity: None,
        };
        let mut identities: Vec<Option<u64>> = Vec::new();
        for (id, id_env, _) in &ids {
            let Hir::CoinId(parent, puzzle, amount) = self.db.hir(*id).clone() else {
                return None;
            };
            identities.push(self.identity(amount, id_env, &mut steps));
            let parent = self.value_of(parent, id_env, FIELDS_DEPTH);
            coin.parent.extend(parent.paths());
            let puzzle = self.value_of(puzzle, id_env, FIELDS_DEPTH);
            let amount = self.value_of(amount, id_env, FIELDS_DEPTH);
            coin.unknown_amount |= amount.unknown;
            coin.puzzle.extend(puzzle.paths());
            coin.amount.extend(amount.paths());
        }
        coin.amount_identity =
            identities[0].filter(|_| identities.iter().all(|id| *id == identities[0]));
        Some(coin)
    }

    /// The nodes that a node has the value of one of, depending on the path, and the environments
    /// they're written in: what's hashed if it's a `sha256` and `hash` is set, along with whether
    /// it is, and otherwise the concatenation, or what can't be looked through. `None` if there
    /// are too many of them.
    fn paths_of(
        &mut self,
        hir: HirId,
        env: &Env,
        depth: usize,
        find: Find,
        steps: &mut usize,
    ) -> Option<Vec<HashedPath>> {
        let mut paths = Vec::new();
        let mut seen = HashSet::new();
        let mut stack = vec![(hir, env.to_vec(), depth)];
        while let Some((hir, env, depth)) = stack.pop() {
            // Paths that lead to the same node have the same value
            if !seen.insert((hir, env.last().map(|frame| frame.id))) {
                continue;
            }
            *steps = steps.checked_sub(1)?;
            match self.db.hir(hir) {
                Hir::Unary(UnaryOp::Sha256 | UnaryOp::Sha256Inline, child)
                    if find == Find::Hash =>
                {
                    paths.push((*child, env, true));
                    continue;
                }
                Hir::CoinId(..) if find == Find::CoinId => {
                    paths.push((hir, env, true));
                    continue;
                }
                Hir::Binary(BinaryOp::Concat, ..) if find == Find::Concat => {
                    paths.push((hir, env, false));
                    continue;
                }
                _ => {}
            }
            if depth == 0 {
                paths.push((hir, env, false));
                continue;
            }
            if let Some((next, next_env)) = self.same_value(hir, &env) {
                stack.push((next, next_env, depth - 1));
                continue;
            }
            match self.db.hir(hir).clone() {
                Hir::If(_, then, else_, _) => {
                    stack.push((else_, env.clone(), depth - 1));
                    stack.push((then, env, depth - 1));
                }
                Hir::Block(block) => {
                    let mut exits = Vec::new();
                    returned_values(self.db, hir, &mut exits);
                    exits.extend(block.reachable_body());
                    for exit in exits.into_iter().rev() {
                        stack.push((exit, env.clone(), depth - 1));
                    }
                }
                Hir::FunctionCall(call) => {
                    let callee = self.visible_callee(call.function, &env, CALLEE_DEPTH);
                    match callee {
                        Some((_, function, _)) if is_unchecked_cast(self.db, &function) => {
                            match call.args.as_slice() {
                                &[arg] => stack.push((arg, env, depth - 1)),
                                _ => paths.push((hir, env, false)),
                            }
                        }
                        // The standard library's `tree_hash` isn't a hash of a concatenation
                        Some((symbol, function, mut callee_env))
                            if !self.visiting.contains(&symbol)
                                && !is_std_tree_hash(self.db, &function) =>
                        {
                            let frame = self.value_frame(
                                hir,
                                (symbol, &function, &callee_env),
                                &call.args,
                                &env,
                            );
                            callee_env.push(frame);
                            stack.push((function.body, callee_env, depth - 1));
                        }
                        _ => paths.push((hir, env, false)),
                    }
                }
                _ => paths.push((hir, env, false)),
            }
        }
        Some(paths)
    }

    /// A number for the value that a node has: two nodes with the same one have the same value
    /// whenever the puzzle runs, so what's asserted of one holds for the other. It's what `let
    /// my_amount = if first { a } else { b }` is, wherever `my_amount` is used, which the solution
    /// data that it holds can't say: that's `a` on one path and `b` on the other.
    ///
    /// Bindings, constants, casts and blocks that nothing leaves early have the identity of
    /// their value, and a parameter that of the argument it's called with. A call is the same
    /// value as another call of the same function with the same arguments, since functions have
    /// no effects; a `for` loop and a lambda capture what's around them, so they're only the
    /// same in the same frame. Any other node is itself, given what its children are: the same
    /// node is the same value in two calls of a helper that pass the same values. `None` if a
    /// part of it has no identity, or the steps run out.
    fn identity(&mut self, hir: HirId, env: &Env, steps: &mut usize) -> Option<u64> {
        let frame = env.last().map_or(0, |frame| frame.id);
        if let Some((known, reads)) = self.identities.get(&(hir, frame)) {
            self.identity_reads.extend(reads);
            return *known;
        }
        *steps = steps.checked_sub(1)?;
        let outer = std::mem::take(&mut self.identity_reads);
        let identity = rue_types::grow_stack(|| self.identity_inner(hir, env, frame, steps));
        let mut reads: Vec<SymbolId> = std::mem::replace(&mut self.identity_reads, outer)
            .into_iter()
            .collect();
        reads.sort_unstable_by_key(Id::index);
        self.identity_reads.extend(&reads);
        // Not what's unknown only since the steps ran out: another look has steps of its own
        if identity.is_some() || *steps > 0 {
            self.identities.insert((hir, frame), (identity, reads));
        }
        identity
    }

    /// The identity of a node's value, and the functions whose parameters it's read from on the
    /// way: the value is another one in each call of any of them. That's more than the solution
    /// data that the value holds says, since an `if` on a loop's item that picks between two
    /// values from outside of the loop holds nothing of the item. A loop, a lambda and a block
    /// that can be left early are read from every function that they're written inside of.
    /// `None` without an identity: what the value is read from isn't all known then.
    fn identity_reads(
        &mut self,
        hir: HirId,
        env: &Env,
        steps: &mut usize,
    ) -> (Option<u64>, Option<Vec<SymbolId>>) {
        let outer = std::mem::take(&mut self.identity_reads);
        let identity = self.identity(hir, env, steps);
        let mut reads: Vec<SymbolId> = std::mem::replace(&mut self.identity_reads, outer)
            .into_iter()
            .collect();
        reads.sort_unstable_by_key(Id::index);
        (identity, identity.is_some().then_some(reads))
    }

    fn identity_inner(
        &mut self,
        hir: HirId,
        env: &Env,
        frame: usize,
        steps: &mut usize,
    ) -> Option<u64> {
        match self.db.hir(hir).clone() {
            Hir::Unresolved => None,
            Hir::Reference(symbol) => match self.db.symbol(symbol) {
                Symbol::Binding(binding) => self.identity(binding.value.hir, env, steps),
                Symbol::Constant(constant) => self.identity(constant.value.hir, env, steps),
                Symbol::Parameter(_) => self.parameter_identity(symbol, env, steps),
                Symbol::Function(function) if function.kind == FunctionKind::Loop => {
                    self.closure_identity("function", symbol, env, steps)
                }
                Symbol::Function(_) => Some(identity_number(("function", symbol.index()))),
                _ => None,
            },
            Hir::Cast(inner) => self.identity(inner, env, steps),
            Hir::Const(expression) => {
                self.identity(expression.result.unwrap_or(expression.value), env, steps)
            }
            // A block that can be left early is only the same value where it's written
            Hir::Block(_) => {
                if let Some((body, body_env)) = self.same_value(hir, env) {
                    self.identity(body, &body_env, steps)
                } else {
                    self.read_frames(env);
                    Some(identity_number(("node", hir.index(), frame)))
                }
            }
            // A branch that raises has no value
            Hir::If(..) if self.same_value(hir, env).is_some() => {
                let (branch, branch_env) = self.same_value(hir, env)?;
                self.identity(branch, &branch_env, steps)
            }
            Hir::Lambda(symbol) => self.closure_identity("lambda", symbol, env, steps),
            Hir::Program(symbol) => Some(identity_number(("program", symbol.index()))),
            Hir::FunctionCall(call) => {
                let function = self.identity(call.function, env, steps)?;
                let mut args = Vec::new();
                for &arg in &call.args {
                    args.push(self.identity(arg, env, steps)?);
                }
                Some(identity_number((
                    "call",
                    function,
                    args,
                    call.nil_terminated,
                )))
            }
            node => {
                let mut children = Vec::new();
                for child in node.children() {
                    children.push(self.identity(child, env, steps)?);
                }
                Some(identity_number(("node", hir.index(), children)))
            }
        }
    }

    /// The identity of what a parameter holds where it's read.
    fn parameter_identity(
        &mut self,
        symbol: SymbolId,
        env: &Env,
        steps: &mut usize,
    ) -> Option<u64> {
        match lookup_arg(env, symbol) {
            Some((args, held)) if args.len() == 1 && !held.is_loop => {
                self.identity_reads.insert(held.callee);
                let caller = held.caller.clone();
                self.identity(args[0], &caller, steps)
            }
            // A loop's parameter holds something else each iteration: the same value only
            // where the body that reads it is walked. So does one with another number of
            // arguments than one, which only a program that doesn't compile has.
            Some((_, held)) => {
                self.identity_reads.insert(held.callee);
                // The arguments aren't looked at, so what they're read from isn't known
                if !held.is_loop {
                    self.read_frames(env);
                    self.read_frames(&held.caller.clone());
                }
                Some(identity_number(("parameter", symbol.index(), held.id)))
            }
            // The entrypoint's own: another value if the puzzle calls its entrypoint again
            None if self.sources.contains(&symbol) || self.curried.contains(&symbol) => {
                self.identity_reads.insert(self.entrypoint);
                Some(identity_number(("parameter", symbol.index())))
            }
            None => None,
        }
    }

    /// The identity of a `for` loop's function or of a lambda, which capture what's around
    /// them: the same function wherever the parameters that its body reads from outside hold
    /// the same values. So a loop that's bound once is the same value where it's asserted and
    /// inside of another loop that continues it, while one that reads an enclosing loop's item
    /// is another one each iteration.
    fn closure_identity(
        &mut self,
        kind: &str,
        symbol: SymbolId,
        env: &Env,
        steps: &mut usize,
    ) -> Option<u64> {
        let mut held = Vec::new();
        for parameter in self.captures(symbol).iter().copied() {
            // One that's not in scope here is a parameter of a function inside of this one
            let in_scope = lookup_arg(env, parameter).is_some()
                || self.sources.contains(&parameter)
                || self.curried.contains(&parameter);
            if in_scope {
                held.push((
                    parameter.index(),
                    self.parameter_identity(parameter, env, steps)?,
                ));
            }
        }
        Some(identity_number((kind, symbol.index(), held)))
    }

    /// The parameters that the body of a loop or a lambda can read besides its own: what it
    /// captures, and the parameters of the loops and lambdas that it refers to, which is more
    /// than it captures when one of them is inside of it. Those aren't in scope where the
    /// function is written, which is how `closure_identity` tells them apart; when one is,
    /// since the function is referred to from inside of that loop, the identity only says less
    /// often that two values are the same. The parameters of a loop around it are never left
    /// out, though its body refers to that loop when it reads the result so far: an inner loop
    /// that reads the outer one's item is another function each iteration.
    ///
    /// Bindings and constants are looked through, since what they read is read where they're
    /// used. Other functions aren't: one that's declared by itself captures nothing.
    fn captures(&mut self, function: SymbolId) -> Rc<Vec<SymbolId>> {
        if let Some(known) = self.captured.get(&function) {
            return known.clone();
        }
        let db = self.db;
        let mut read: HashSet<SymbolId> = HashSet::new();
        let mut visited: HashSet<HirId> = HashSet::new();
        let mut stack: Vec<HirId> = Vec::new();
        let mut own: &[SymbolId] = &[];
        if let Symbol::Function(function) = db.symbol(function) {
            own = &function.parameters;
            stack.push(function.body);
        }
        while let Some(hir) = stack.pop() {
            if !visited.insert(hir) {
                continue;
            }
            let node = db.hir(hir);
            match node {
                Hir::Reference(symbol) => match db.symbol(*symbol) {
                    Symbol::Parameter(_) => {
                        read.insert(*symbol);
                    }
                    Symbol::Binding(binding) => stack.push(binding.value.hir),
                    Symbol::Constant(constant) => stack.push(constant.value.hir),
                    Symbol::Function(function) if function.kind == FunctionKind::Loop => {
                        stack.push(function.body);
                    }
                    _ => {}
                },
                Hir::Lambda(symbol) | Hir::Program(symbol) => {
                    if let Symbol::Function(function) = db.symbol(*symbol) {
                        stack.push(function.body);
                    }
                }
                Hir::Block(block) => {
                    for statement in &block.statements {
                        if let Statement::Let(symbol, _) = statement
                            && let Symbol::Binding(binding) = db.symbol(*symbol)
                        {
                            stack.push(binding.value.hir);
                        }
                    }
                }
                _ => {}
            }
            stack.extend(node.children());
        }
        let mut captured: Vec<SymbolId> = read
            .into_iter()
            .filter(|parameter| !own.contains(parameter))
            .collect();
        captured.sort_unstable_by_key(Id::index);
        let captured = Rc::new(captured);
        self.captured.insert(function, captured.clone());
        captured
    }

    /// Records that a value is read from everything that's in scope where it's written (see
    /// `identity_reads`): the functions of the environment's frames, and of the environments
    /// that their arguments are written in, since a parameter holds what it's called with. A
    /// lambda that's written outside of a loop and called inside of it has a frame whose
    /// caller is the loop's body, though its own environment doesn't have the loop's frame.
    fn read_frames(&mut self, env: &Env) {
        // The entrypoint's parameters are in scope everywhere
        self.identity_reads.insert(self.entrypoint);
        let mut seen: HashSet<usize> = HashSet::new();
        let mut stack: Vec<Rc<Frame>> = env.to_vec();
        while let Some(frame) = stack.pop() {
            if seen.insert(frame.id) {
                self.identity_reads.insert(frame.callee);
                stack.extend(frame.caller.iter().cloned());
            }
        }
    }

    /// The identities of the values that a node's value is built from, whichever path it takes:
    /// its own, and those of what it's computed from by arithmetic. Bindings, casts, arguments
    /// and visible functions are looked through; an `if`, or a block with several exits, is
    /// built from what all of its paths are. `my_amount - fee(w)` is built from `my_amount`,
    /// and so is `if deposit { my_amount + d } else { my_amount - d }`.
    ///
    /// Memoized like a value, by node, innermost frame and the functions being walked: without
    /// that, a chain of `if`s that are each built from the one before is looked at once for
    /// every way through it. What the steps cut short isn't kept, and holds less than it could,
    /// which only ties less.
    fn built_from(&mut self, hir: HirId, env: &Env, steps: &mut usize) -> HashSet<u64> {
        let (frame, visiting, _) = self.memo_context(env);
        let key = (hir, frame, visiting);
        if let Some(known) = self.built.get(&key) {
            return known.clone();
        }
        let cut = self.built_cut;
        let held = rue_types::grow_stack(|| self.built_from_inner(hir, env, steps));
        if *steps == 0 {
            self.built_cut += 1;
        }
        if self.built_cut == cut {
            self.built.insert(key, held.clone());
        }
        held
    }

    fn built_from_inner(&mut self, hir: HirId, env: &Env, steps: &mut usize) -> HashSet<u64> {
        let mut held = HashSet::new();
        let (mut hir, mut env) = (hir, env.to_vec());
        loop {
            held.extend(self.identity(hir, &env, steps));
            let Some(left) = steps.checked_sub(1) else {
                return held;
            };
            *steps = left;
            match self.same_value(hir, &env) {
                Some(next) => (hir, env) = next,
                None => break,
            }
        }
        // What every one of the nodes is built from
        let mut common = |walker: &mut Self, nodes: Vec<HirId>, env: &Env| {
            let mut all: Option<HashSet<u64>> = None;
            for node in nodes {
                let part = walker.built_from(node, env, steps);
                all = Some(match all {
                    None => part,
                    Some(all) => all.intersection(&part).copied().collect(),
                });
            }
            all.unwrap_or_default()
        };
        match self.db.hir(hir).clone() {
            Hir::If(_, then, else_, _) => held.extend(common(self, vec![then, else_], &env)),
            Hir::Block(block) => {
                let mut exits = Vec::new();
                returned_values(self.db, hir, &mut exits);
                exits.extend(block.reachable_body());
                held.extend(common(self, exits, &env));
            }
            Hir::Binary(
                BinaryOp::Add | BinaryOp::Sub | BinaryOp::Mul | BinaryOp::Div | BinaryOp::Mod,
                left,
                right,
            ) => {
                held.extend(common(self, vec![left], &env));
                held.extend(common(self, vec![right], &env));
            }
            Hir::Unary(UnaryOp::Plus | UnaryOp::Neg, child) => {
                held.extend(common(self, vec![child], &env));
            }
            // A field of a struct or a pair that's written in the same function, read through
            // bindings: what's written for it (`let p = Payment { amount: m - w, .. }; p.amount`)
            Hir::FieldAccess(access) if matches!(access.kind, FieldKind::Path(_)) => {
                if let Some((field, constant)) = self.resolve_field(access.value, &access.name) {
                    // In a const expression, what the calls there are given is constant too
                    let saved = self.in_const;
                    self.in_const |= constant;
                    held.extend(common(self, vec![field], &env));
                    self.in_const = saved;
                }
            }
            // Likewise a part of a pair, which only a pair that's written as one has: a struct
            // can have a field of that name somewhere else
            Hir::Unary(op @ (UnaryOp::First | UnaryOp::Rest), child) => {
                let mut base = child;
                for _ in 0..CALLEE_DEPTH {
                    match self.db.hir(base) {
                        Hir::Reference(symbol) => match self.db.symbol(*symbol) {
                            Symbol::Binding(binding) => base = binding.value.hir,
                            Symbol::Constant(constant) => base = constant.value.hir,
                            _ => break,
                        },
                        _ => break,
                    }
                }
                if let Hir::Pair(first, rest) = self.db.hir(base) {
                    let part = if op == UnaryOp::First { *first } else { *rest };
                    held.extend(common(self, vec![part], &env));
                }
            }
            Hir::FunctionCall(call) => {
                match self.visible_callee(call.function, &env, CALLEE_DEPTH) {
                    Some((_, function, _)) if is_unchecked_cast(self.db, &function) => {
                        if let &[arg] = call.args.as_slice() {
                            held.extend(common(self, vec![arg], &env));
                        }
                    }
                    // A function that calls itself isn't looked into again from inside
                    Some((symbol, function, mut callee_env))
                        if !self.visiting.contains(&symbol)
                            && !self.building.contains(&symbol)
                            && !is_std_tree_hash(self.db, &function) =>
                    {
                        let frame = self.value_frame(
                            hir,
                            (symbol, &function, &callee_env),
                            &call.args,
                            &env,
                        );
                        callee_env.push(frame);
                        self.building.push(symbol);
                        held.extend(common(self, vec![function.body], &callee_env));
                        self.building.pop();
                    }
                    _ => {}
                }
            }
            _ => {}
        }
        held
    }

    /// The node that a node has the value of, and the environment it's written in.
    fn same_value(&self, hir: HirId, env: &Env) -> Option<(HirId, Vec<Rc<Frame>>)> {
        match self.db.hir(hir) {
            Hir::Reference(symbol) => match self.db.symbol(*symbol) {
                Symbol::Binding(binding) => Some((binding.value.hir, env.to_vec())),
                Symbol::Constant(constant) => Some((constant.value.hir, env.to_vec())),
                Symbol::Parameter(_) => {
                    let (args, frame) = lookup_arg(env, *symbol)?;
                    // A loop's parameter holds something else each iteration
                    (args.len() == 1 && !frame.is_loop).then(|| (args[0], frame.caller.to_vec()))
                }
                _ => None,
            },
            Hir::Cast(inner) => Some((*inner, env.to_vec())),
            // A branch that raises has no value
            Hir::If(_, then, else_, _) => {
                if always_raises(self.db, *then, EXIT_DEPTH) {
                    Some((*else_, env.to_vec()))
                } else if always_raises(self.db, *else_, EXIT_DEPTH) {
                    Some((*then, env.to_vec()))
                } else {
                    None
                }
            }
            Hir::Const(expression) => {
                Some((expression.result.unwrap_or(expression.value), env.to_vec()))
            }
            Hir::Block(block) => unleft_body(self.db, block).map(|body| (body, env.to_vec())),
            _ => None,
        }
    }

    /// The values that are concatenated into a value, in order. One that isn't a concatenation
    /// is a single leaf. Looks through bindings, casts, constants, visible function calls and
    /// blocks without control flow, so a preimage built inside a helper is still split.
    fn concat_leaves(
        &mut self,
        hir: HirId,
        env: &Env,
        depth: usize,
        leaves: &mut Vec<(HirId, Vec<Rc<Frame>>)>,
    ) {
        // Iterative with an explicit stack: a long concatenation chain must not overflow the
        // call stack, and each level looks through calls and bindings for a concatenation.
        let mut stack = vec![(hir, env.to_vec(), depth)];
        while let Some((hir, env, depth)) = stack.pop() {
            if leaves.len() >= 512 {
                // Fail closed: too many leaves to split reliably; treat the rest as one leaf.
                leaves.push((hir, env));
                continue;
            }
            let mut cursor = (hir, env);
            let mut remaining = depth;
            loop {
                if let Hir::Binary(BinaryOp::Concat, left, right) = self.db.hir(cursor.0) {
                    stack.push((*right, cursor.1.clone(), remaining));
                    stack.push((*left, cursor.1.clone(), remaining));
                    break;
                }
                if remaining == 0 {
                    leaves.push(cursor);
                    break;
                }
                remaining -= 1;
                let next = if let Hir::FunctionCall(call) = self.db.hir(cursor.0) {
                    match self.visible_callee(call.function, &cursor.1, CALLEE_DEPTH) {
                        Some((_, function, _)) if is_unchecked_cast(self.db, &function) => {
                            // An unchecked_cast doesn't change the value: look through to its
                            // argument.
                            match call.args.as_slice() {
                                &[arg] => Some((arg, cursor.1.clone())),
                                _ => None,
                            }
                        }
                        Some((symbol, function, mut callee_env))
                            if !self.visiting.contains(&symbol) =>
                        {
                            // A structural hash (the standard library's `tree_hash`) is not a
                            // concatenation of its arguments: looking inside it would split the
                            // preimage at the hash's internal structure, not at the announcement
                            // id's. Treat it as a single leaf.
                            let structural_hash = function
                                .name
                                .as_ref()
                                .is_some_and(|name| name.text() == "tree_hash")
                                && self.db.hir_srcloc(function.body).is_some_and(|srcloc| {
                                    matches!(srcloc.source.kind, SourceKind::Std(_))
                                });
                            if structural_hash {
                                None
                            } else {
                                let frame = self.value_frame(
                                    cursor.0,
                                    (symbol, &function, &callee_env),
                                    &call.args,
                                    &cursor.1,
                                );
                                callee_env.push(frame);
                                Some((function.body, callee_env))
                            }
                        }
                        _ => None,
                    }
                } else {
                    self.same_value(cursor.0, &cursor.1)
                };
                let Some(next) = next else {
                    leaves.push(cursor);
                    break;
                };
                cursor = next;
            }
        }
    }

    /// The value of a node: its taint, its fields resolved through constructors and bindings
    /// while the depth lasts, and whether it's unknown. Memoized by the node, the innermost
    /// frame, the functions being walked (a recursive cut changes the result) and the depth —
    /// without the memo, a chain of `let`s that each reference the previous twice is
    /// exponential.
    fn value_of(&mut self, hir: HirId, env: &Env, depth: usize) -> Value {
        // A constant, which the compiler has the value of: it isn't worked out again from what
        // it's written as, which can be a large tree of calls for a single atom
        if self.in_const {
            let mut value = Value::default();
            value.set_single_alternative();
            return value;
        }
        self.steps += 1;
        if self.steps > STEP_BUDGET {
            // Fail loud: an unknown value is reported as a use wherever it flows, never
            // treated as binding.
            self.budget_exceeded = true;
            return Value {
                unknown: true,
                ..Value::default()
            };
        }
        // A value that no loop was cut in is the same whichever loops are being evaluated once
        // more. Without this, a fold whose initial value is another fold is evaluated twice as
        // often for each fold in the chain.
        let (frame, visiting, unrolling) = self.memo_context(env);
        let independent = (hir, frame, visiting, None, depth);
        let key = (hir, frame, visiting, Some(unrolling), depth);
        if let Some((cached, cut)) = self.memo.get(&independent).or_else(|| self.memo.get(&key)) {
            self.cut_loops.extend(cut);
            return cached.clone();
        }
        let outer_cut = std::mem::take(&mut self.cut_loops);
        let mut value = rue_types::grow_stack(|| self.value_of_inner(hir, env, depth));
        // Default: a value that didn't explicitly set its alternatives isn't one of several
        // depending on the path, so it carries a single alternative with its own taint.
        if value.alternatives.is_empty() {
            value.set_single_alternative();
        }
        // Literals that are nested through bindings share their parts, but their values don't.
        // Without its fields, a projection is one of everything that the value holds.
        if value.exceeds(FIELD_NODE_CAP) {
            value.fields.clear();
        }
        let cut = std::mem::replace(&mut self.cut_loops, outer_cut);
        self.cut_loops.extend(&cut);
        // The size of the taint sets is work too: a chain that doubles its entries each call
        // is exponential in memory within a step budget that only counts calls. Count the
        // entries, and cap the set — truncation is fail-loud because the value is marked
        // unknown, which is reported wherever it flows and never treated as binding.
        self.steps = self.steps.saturating_add(value.taint.len());
        if value.taint.len() > TAINT_CAP {
            let mut entries: Vec<Entry> = value.taint.drain().collect();
            entries.sort_by(|a, b| {
                (a.parameter.index(), &a.path, a.structural).cmp(&(
                    b.parameter.index(),
                    &b.path,
                    b.structural,
                ))
            });
            value.taint = entries.into_iter().take(TAINT_CAP).collect();
            value.unknown = true;
            self.budget_exceeded = true;
        }
        if self.steps > STEP_BUDGET {
            self.budget_exceeded = true;
        }
        let key = if cut.is_empty() { independent } else { key };
        self.memo.insert(key, (value.clone(), cut));
        value
    }

    /// What a memoized value depends on besides its node and depth: the innermost frame, the
    /// functions being walked, and the loops being evaluated once more.
    fn memo_context(&self, env: &Env) -> (usize, u64, Vec<SymbolId>) {
        let mut hasher = std::collections::hash_map::DefaultHasher::new();
        let mut visiting: Vec<usize> = self.visiting.iter().map(Id::index).collect();
        visiting.sort_unstable();
        visiting.hash(&mut hasher);
        let mut unrolling: Vec<SymbolId> = self.unrolling.iter().copied().collect();
        unrolling.sort_unstable_by_key(Id::index);
        let frame = env.last().map_or(0, |frame| frame.id);
        (frame, hasher.finish(), unrolling)
    }

    /// The frame of a call that's being evaluated, memoized like its value: the values inside the
    /// callee are memoized by the frame, so a new one for each depth the call is evaluated at
    /// would evaluate a chain of calls exponentially often.
    ///
    /// `written` is the environment that the callee is written in, which its body is evaluated
    /// in with the frame after it. It's a part of the key, since the values in the body are
    /// memoized by the frame alone: when the callee is one of several (`visible_callees`), two
    /// of them can be the same lambda, returned by two calls of a helper that it captures
    /// different values from, and with one frame for both the body would be evaluated once, for
    /// whichever comes first.
    fn value_frame(
        &mut self,
        hir: HirId,
        (callee, function, written): (SymbolId, &FunctionSymbol, &Env),
        args: &[HirId],
        env: &Env,
    ) -> Rc<Frame> {
        let (frame, visiting, unrolling) = self.memo_context(env);
        // The callee is a part of the key: a call whose callee is one of several functions has a
        // frame for each
        let written = written.last().map_or(0, |frame| frame.id);
        let independent = (hir, frame, visiting, None, callee, written);
        let key = (hir, frame, visiting, Some(unrolling), callee, written);
        if let Some((cached, cut)) = self
            .frames
            .get(&independent)
            .or_else(|| self.frames.get(&key))
        {
            self.cut_loops.extend(cut);
            return cached.clone();
        }
        let outer_cut = std::mem::take(&mut self.cut_loops);
        let frame = self.call_frame(callee, function, args, env);
        let cut = std::mem::replace(&mut self.cut_loops, outer_cut);
        self.cut_loops.extend(&cut);
        let key = if cut.is_empty() { independent } else { key };
        self.frames.insert(key, (frame.clone(), cut));
        frame
    }

    /// The value of a projection (`first`, `rest`) on a base: resolved through the base's
    /// fields when they're known, otherwise extending every path the base may hold,
    /// structurally only when the base is a single parameter path.
    fn project(&mut self, value: &mut Value, child: HirId, env: &Env, depth: usize, name: &str) {
        let base = self.value_of(child, env, depth.saturating_sub(1));
        if let Some(field) = base.fields.get(name) {
            *value = field.clone();
            return;
        }
        let distinct: HashSet<(SymbolId, Vec<String>)> = base
            .taint
            .iter()
            .map(|entry| (entry.parameter, entry.path.clone()))
            .collect();
        let precise = base.pure && distinct.len() <= 1;
        let step = match name {
            "first" => Some([TypePath::First]),
            "rest" => Some([TypePath::Rest]),
            _ => None,
        };
        let name = viewed_name(name, base.view, false);
        let positions = &self.positions_of;
        // Extending the path is only sound when the base is a single precise projection
        // chain: projecting an impure value (a constructed container, a merged aggregate)
        // would invent a path segment that a binding elsewhere could then appear to cover.
        // Keeping the base path is conservative — it can only over-report.
        let read = |entry: &Entry| {
            let mut path = entry.path.clone();
            if precise {
                path.push(name.clone());
                let steps = step.as_ref().map(|step| &step[..]);
                note_position(positions, entry.parameter, &entry.path, &path, steps);
            }
            Entry {
                parameter: entry.parameter,
                path,
                structural: entry.structural && precise,
                loop_root: entry.loop_root.clone(),
            }
        };
        value.taint = base.taint.iter().map(&read).collect();
        value.unknown = base.unknown;
        value.opaque = base.opaque;
        value.direct = base.direct;
        value.computed = base.computed;
        // A field only inherits the base's curried flag when the base carries no solution data
        // at all: a curried sibling must not vouch for an unrelated solution-chosen field.
        // A curried callee does vouch for its result (a curried function vouches for its result), through `vouched`.
        value.curried = base.curried && (base.taint.is_empty() || base.vouched);
        value.vouched = base.vouched;
        value.pure = precise;
        value.bare = base.bare;
        value.view = base.view;
        value.inexact = base.inexact || (!precise && !base.taint.is_empty());
        value.split_projection(read_paths(&base.alternatives, read, true));
        if value.inexact {
            value
                .alternatives
                .iter_mut()
                .for_each(Alternative::set_inexact);
        }
    }

    /// Reads a value as the type that `unchecked_cast` gives it. It's the same value, but its fields
    /// are read by the names of that type, which can be laid out differently.
    fn view_as(&self, value: &mut Value, cast: HirId, inner: HirId) {
        let (Some(ty), Some(_)) = (self.db.hir_type(cast), self.db.hir_type(inner)) else {
            value.fields.clear();
            value.clear_pure();
            return;
        };
        if !cast_reinterprets(self.db, cast, inner) {
            return;
        }
        value.fields.clear();
        value.view = layout_key(self.db, ty, EXIT_DEPTH, &mut 0).map(|key| {
            let mut hasher = std::collections::hash_map::DefaultHasher::new();
            key.hash(&mut hasher);
            hasher.finish()
        });
        if value.view.is_none() {
            value.clear_pure();
        }
    }

    fn value_of_inner(&mut self, hir: HirId, env: &Env, depth: usize) -> Value {
        let mut value = Value::default();
        match self.db.hir(hir) {
            Hir::Reference(symbol) => match self.db.symbol(*symbol) {
                Symbol::Parameter(_) => {
                    if let Some(passed) = lookup(env, *symbol) {
                        value = passed.clone();
                    } else if self.sources.contains(symbol) {
                        value.taint.insert(Entry {
                            parameter: *symbol,
                            path: Vec::new(),
                            structural: true,
                            loop_root: Vec::new(),
                        });
                        value.pure = true;
                        value.direct = true;
                    } else if self.curried.contains(symbol) {
                        value.curried = true;
                        value.bare = true;
                    }
                }
                Symbol::Binding(binding) => value = self.value_of(binding.value.hir, env, depth),
                Symbol::Constant(constant) => value = self.value_of(constant.value.hir, env, depth),
                _ => {}
            },
            Hir::FieldAccess(access) => {
                let base = self.value_of(access.value, env, depth.saturating_sub(1));
                let (name, structural, steps) = match &access.kind {
                    FieldKind::Path(steps) => (access.name.as_str(), true, Some(&steps[..])),
                    FieldKind::Length => ("length", false, None),
                };
                let is_struct = self
                    .db
                    .hir_type(access.value)
                    .is_none_or(|ty| may_be_struct(self.db, ty));
                let positions = (&self.positions_of, steps);
                value = read_field(&base, name, is_struct, structural, positions);
            }
            Hir::Struct(initializer) => {
                for field in &initializer.fields {
                    let field_value = self.value_of(field.value, env, depth.saturating_sub(1));
                    value.taint.extend(field_value.taint.iter().cloned());
                    value.unknown |= field_value.unknown;
                    value.opaque |= field_value.opaque;
                    value.direct |= field_value.direct;
                    value.computed |= field_value.computed;
                    value.curried |= field_value.curried;
                    value.alternatives = combine(
                        std::mem::take(&mut value.alternatives),
                        field_value.alternatives.clone(),
                    );
                    if depth > 0 {
                        value.fields.insert(field.name.clone(), field_value);
                    }
                }
                if let Some(tail) = &initializer.tail {
                    let tail_value = self.value_of(tail.value, env, depth.saturating_sub(1));
                    value.taint.extend(tail_value.taint.iter().cloned());
                    value.unknown |= tail_value.unknown;
                    value.opaque |= tail_value.opaque;
                    value.direct |= tail_value.direct;
                    value.computed |= tail_value.computed;
                    value.curried |= tail_value.curried;
                    value.alternatives = combine(
                        std::mem::take(&mut value.alternatives),
                        tail_value.alternatives.clone(),
                    );
                    // The fields that aren't written are those of the value that's updated: read
                    // from the struct, each is what it is there, not one of everything that the
                    // struct holds
                    if depth > 0 {
                        for (name, field_value) in
                            self.tail_fields(initializer, env, depth.saturating_sub(1))
                        {
                            value.fields.insert(name, field_value);
                        }
                    }
                }
            }
            Hir::Pair(first, rest) => {
                let first_value = self.value_of(*first, env, depth.saturating_sub(1));
                let rest_value = self.value_of(*rest, env, depth.saturating_sub(1));
                value.taint.extend(first_value.taint.iter().cloned());
                value.taint.extend(rest_value.taint.iter().cloned());
                value.unknown |= first_value.unknown || rest_value.unknown;
                value.opaque |= first_value.opaque || rest_value.opaque;
                value.direct |= first_value.direct || rest_value.direct;
                value.computed |= first_value.computed || rest_value.computed;
                value.curried |= first_value.curried || rest_value.curried;
                value.alternatives = combine(
                    first_value.alternatives.clone(),
                    rest_value.alternatives.clone(),
                );
                if depth > 0 {
                    value.fields.insert("first".to_string(), first_value);
                    value.fields.insert("rest".to_string(), rest_value);
                }
            }
            Hir::List(list) => {
                // Built from the end like the cons cells it's laid out as. The last item of a
                // list that isn't nil-terminated is the rest of it, not an item.
                let (items, spread) = match list.items.split_last() {
                    Some((&last, items)) if !list.nil_terminated => (items, Some(last)),
                    _ => (list.items.as_slice(), None),
                };
                let items = items.to_vec();
                if let Some(spread) = spread {
                    value = self.value_of(spread, env, depth);
                }
                for (index, &item) in items.iter().enumerate().rev() {
                    let first = self.value_of(item, env, depth.saturating_sub(1));
                    let rest = std::mem::take(&mut value);
                    value.taint = first.taint.union(&rest.taint).cloned().collect();
                    value.unknown = first.unknown || rest.unknown;
                    value.opaque = first.opaque || rest.opaque;
                    value.direct = first.direct || rest.direct;
                    value.computed = first.computed || rest.computed;
                    value.curried = first.curried || rest.curried;
                    value.alternatives =
                        combine(first.alternatives.clone(), rest.alternatives.clone());
                    if depth > 0 && index < 16 {
                        value.fields.insert("first".to_string(), first);
                        value.fields.insert("rest".to_string(), rest);
                    }
                }
            }
            // The branches' values derive from the solution, but which branch is taken depends
            // on the condition, so the derivation isn't structural (see the module docs).
            Hir::If(_, then, else_, _) => {
                // A branch that raises has no value
                let mut branches = Vec::new();
                for branch in [*then, *else_] {
                    if !always_raises(self.db, branch, EXIT_DEPTH) {
                        branches.push(self.value_of(branch, env, depth.saturating_sub(1)));
                    }
                }
                value = Value::join(branches);
            }
            Hir::Block(block) => {
                value = self.block_value(block, env, depth);
            }
            Hir::FunctionCall(call) => {
                // The callee, or the functions that it's one of when it's chosen where the
                // analysis can see it: the call then returns what one of them does. If it can
                // also be something else, such as a curried function on another path, the call
                // returns what that does on that path, which isn't seen.
                let (callees, elsewhere) =
                    if let Some(callee) = self.visible_callee(call.function, env, CALLEE_DEPTH) {
                        (vec![callee], false)
                    } else {
                        let (callees, elsewhere, _) = self.visible_callees(call.function, env);
                        (callees, elsewhere)
                    };
                if !callees.is_empty() {
                    let mut results = Vec::new();
                    for (symbol, function, callee_env) in callees {
                        results.push(self.call_value(
                            hir,
                            &call.args,
                            (symbol, &function, callee_env),
                            env,
                            depth,
                        ));
                    }
                    if elsewhere {
                        results.push(self.unseen_call(call, env));
                    }
                    value = if results.len() == 1 {
                        results.remove(0)
                    } else {
                        Value::join(results)
                    };
                } else if let Hir::Reference(symbol) = self.db.hir(call.function)
                    && let Symbol::Function(function) = self.db.symbol(*symbol)
                    && function.kind == FunctionKind::External
                {
                    // An external (a builtin such as `sha256`) derives its result from its
                    // arguments, non-structurally: the inputs can change while the result stays
                    // the same (byte boundaries move under concatenation).
                    for &arg in &call.args {
                        let arg_value = self.value_of(arg, env, FIELDS_DEPTH);
                        value.taint.extend(derived(arg_value.taint));
                        value.unknown |= arg_value.unknown;
                        value.opaque |= arg_value.opaque;
                        value.direct |= arg_value.direct;
                        value.computed |= arg_value.computed;
                        value.curried |= arg_value.curried;
                        value.alternatives = combine(
                            std::mem::take(&mut value.alternatives),
                            arg_value.alternatives,
                        );
                    }
                    value.set_computed();
                } else {
                    value = self.unseen_call(call, env);
                }
            }
            // A function value: whatever it returns derives from its captures, which are read
            // in the environment it was defined in. Its parameters are bound at the call site,
            // so they read clean here; the result is unknown because the arguments aren't known.
            Hir::Lambda(symbol) => {
                if let Symbol::Function(function) = self.db.symbol(*symbol)
                    && function.kind != FunctionKind::External
                {
                    let body = self.value_of(function.body, env, depth.saturating_sub(1));
                    value.curried = body.curried;
                    value.taint = derived(body.taint);
                    value.unknown = true;
                    value.computed = body.computed;
                    value.alternatives = built(body.alternatives);
                    value.set_computed();
                }
            }
            // A guard's value is a Bool that doesn't carry the checked value's data.
            Hir::Guard(_) => {}
            Hir::Const(expression) => {
                value = self.value_of(expression.result.unwrap_or(expression.value), env, depth);
            }
            Hir::Cast(inner) => {
                value = self.value_of(*inner, env, depth);
                if cast_reinterprets(self.db, hir, *inner) {
                    // The cast reinterprets the value's layout, so paths of field names into it
                    // are meaningless and the resolved fields belong to the old layout:
                    // attribute the flows to the whole parameter, non-structurally, and drop
                    // the fields.
                    value.taint = value
                        .taint
                        .into_iter()
                        .map(|entry| Entry {
                            parameter: entry.parameter,
                            path: Vec::new(),
                            structural: false,
                            // The base path is meaningless after a reinterpreting cast; keep
                            // the loop identity with an empty base, which fails closed.
                            loop_root: entry
                                .loop_root
                                .iter()
                                .map(|(symbol, _)| (*symbol, Vec::new()))
                                .collect(),
                        })
                        .collect();
                    value.fields.clear();
                    value.clear_pure();
                    value.view = None;
                }
            }
            // A coin id is a structural hash of its components: the parent and puzzle hash are
            // fixed width, so the boundaries are fixed and changing any component changes the
            // id — like `tree_hash`, it binds what it hashes.
            Hir::CoinId(..) => {
                for child in self.db.hir(hir).children() {
                    let child_value = self.value_of(child, env, FIELDS_DEPTH);
                    value.taint.extend(child_value.taint.iter().cloned());
                    value.unknown |= child_value.unknown;
                    value.opaque |= child_value.opaque;
                    value.direct |= child_value.direct;
                    value.computed |= child_value.computed;
                    value.curried |= child_value.curried;
                    value.alternatives = combine(
                        std::mem::take(&mut value.alternatives),
                        child_value.alternatives,
                    );
                }
                value.set_computed();
            }
            // `first` and `rest` are projections, like field accesses: they extend the path
            // precisely when the base is a single parameter path. (Loop items are read with
            // these operations, so without this a loop item would keep the whole list's path
            // and a signature over the first item would appear to cover every item.)
            Hir::Unary(UnaryOp::First, child) => {
                self.project(&mut value, *child, env, depth, "first");
            }
            Hir::Unary(UnaryOp::Rest, child) => {
                self.project(&mut value, *child, env, depth, "rest");
            }
            // Operations derive a new value from their operands: the inputs can change while the
            // result stays the same, so the flows are non-structural.
            node => {
                for child in node.children() {
                    let child_value = self.value_of(child, env, FIELDS_DEPTH);
                    value.taint.extend(derived(child_value.taint));
                    value.unknown |= child_value.unknown;
                    value.opaque |= child_value.opaque;
                    value.direct |= child_value.direct;
                    value.computed |= child_value.computed;
                    value.curried |= child_value.curried;
                    value.alternatives = combine(
                        std::mem::take(&mut value.alternatives),
                        child_value.alternatives,
                    );
                }
                value.set_computed();
            }
        }
        value
    }

    /// The value of a call whose callee can't be seen into — a function-typed parameter, an
    /// `if` result — on the paths where it's that: the relayer chooses what it returns, so the
    /// result is unknown rather than clean. It derives from the arguments and from the callee
    /// expression itself, non-structurally — the callee may be a helper's parameter holding an
    /// entrypoint parameter, or a lambda capturing solution data. A callee that carries solution
    /// data vouches for nothing: it can ignore its arguments, so no curried argument or callee
    /// binds the result. A callee that is itself curried and clean vouches for the result
    /// (accepted limit 6): projections inherit curried through the `vouched` flag.
    fn unseen_call(&mut self, call: &crate::FunctionCall, env: &Env) -> Value {
        let mut value = Value::default();
        for &arg in &call.args {
            let arg_value = self.value_of(arg, env, FIELDS_DEPTH);
            value.taint.extend(derived(arg_value.taint));
        }
        let callee_value = self.value_of(call.function, env, FIELDS_DEPTH);
        let callee_clean = callee_value.taint.is_empty();
        value.vouched = callee_clean
            && callee_value
                .alternatives
                .iter()
                .all(|alternative| alternative.curried);
        value.curried = value.vouched;
        value.taint.extend(derived(callee_value.taint));
        value.unknown = true;
        value.opaque = true;
        if !value.vouched {
            value.alternatives = split_entries(value.single_alternative());
        }
        value
    }

    /// The value of a call to a function whose body is visible: what the body returns with the
    /// parameters holding the arguments, or what the arguments give if the call is recursive.
    fn call_value(
        &mut self,
        hir: HirId,
        args: &[HirId],
        (symbol, function, mut callee_env): (SymbolId, &FunctionSymbol, Vec<Rc<Frame>>),
        env: &Env,
        depth: usize,
    ) -> Value {
        let mut value = Value::default();
        // The standard library's `tree_hash` is a structural hash: it binds the
        // whole value, so the flows keep their structural flag instead of being
        // walked through its body. A user function that shadows the name isn't one.
        let structural_hash = function
            .name
            .as_ref()
            .is_some_and(|name| name.text() == "tree_hash")
            && self
                .db
                .hir_srcloc(function.body)
                .is_some_and(|srcloc| matches!(srcloc.source.kind, SourceKind::Std(_)));
        // The arguments are evaluated before the callee is marked as being walked,
        // so a nested call to the same function in an argument isn't cut as
        // recursive; only a call from inside the body is.
        let frame = self.value_frame(hir, (symbol, function, &callee_env), args, env);
        if is_unchecked_cast(self.db, function) {
            for &arg in args {
                value = self.value_of(arg, env, depth);
                self.view_as(&mut value, hir, arg);
            }
        } else if structural_hash {
            for &arg in args {
                let arg_value = self.value_of(arg, env, FIELDS_DEPTH);
                value.taint.extend(arg_value.taint.iter().cloned());
                value.unknown |= arg_value.unknown;
                value.opaque |= arg_value.opaque;
                value.direct |= arg_value.direct;
                value.computed |= arg_value.computed;
                value.curried |= arg_value.curried;
                value.alternatives = combine(
                    std::mem::take(&mut value.alternatives),
                    arg_value.alternatives,
                );
            }
            value.set_computed();
        } else if self.visiting.insert(symbol) {
            // The callee's body runs in the environment its expression was written
            // in (a lambda passed as an argument captures its definition site),
            // plus the frame mapping its parameters to the arguments.
            callee_env.push(frame);
            let body = self.value_of(function.body, &callee_env, depth);
            value.taint = body.taint;
            value.unknown = body.unknown;
            value.opaque = body.opaque;
            value.direct = body.direct;
            value.computed = body.computed;
            value.curried = body.curried;
            value.vouched = body.vouched;
            value.bare = body.bare;
            value.alternatives = body.alternatives;
            // The result is exactly what the body constructs, so its resolved
            // fields and its purity carry over: a call that returns a parameter
            // unchanged keeps the parameter's path.
            value.pure = body.pure;
            value.view = body.view;
            if depth > 0 {
                value.fields = body.fields;
            }
            self.visiting.remove(&symbol);
            self.cut_loops.remove(&symbol);
        } else {
            // A recursive call, cut where the function is already being walked. Fail
            // closed: the result derives from the arguments, non-structurally, and is
            // unknown — deeper iterations aren't examined (see the module docs).
            let mut holds_curried = false;
            for &arg in args {
                let arg_value = self.value_of(arg, env, FIELDS_DEPTH);
                // On any path: the merged flag is unset if another path is solution data alone
                holds_curried |= arg_value.curried
                    || arg_value
                        .alternatives
                        .iter()
                        .any(|path| path.curried || path.reads_curried);
                value.curried |= arg_value.curried;
                value.taint.extend(derived(arg_value.taint));
                value.unknown = true;
                value.opaque |= arg_value.opaque;
                value.direct |= arg_value.direct;
            }
            // What a deeper call does with the arguments isn't seen: it may return what it
            // computes from a curried value that one of them holds, even one that this call
            // returns as it is. (`nth(xs.rest, n - 1)` doesn't, but telling that apart takes
            // more than the arguments: a deeper call can hash an item that this one skips, swap
            // two fields of what it returns, or be passed another function to call.)
            value.computed = holds_curried;
            // Nor which of the arguments it returns: `best(xs.rest, if xs.first > m { xs.first }
            // else { m })` is one of the two, and `pick(b, a, n - 1)` the other one every time. So
            // the result isn't known to hold any of the solution data that it's given.
            value.inexact = true;
            if value.computed && !value.curried {
                // The value isn't an anchor, since an argument is solution data alone on some
                // path, but it may still be what's computed from the curried value on another
                value.alternatives = value.single_alternative();
                value.alternatives.push(Alternative {
                    computed: true,
                    reads_curried: true,
                    ..Alternative::default()
                });
            }
            if function.kind == FunctionKind::Loop {
                value.repeats = true;
                self.cut_loops.insert(symbol);
                value
                    .taint
                    .extend(self.captured_by_loop(symbol, function, env));
            }
        }
        value
    }

    /// The solution data a loop's result holds that isn't passed to it: its recursive call only
    /// passes on what's left of the list, while the body captures the rest, such as a fold's
    /// initial value (`fold s = State { left: total }`) or what an iteration puts in the state
    /// for the next one to use. Which iteration a value comes from isn't known, so it's
    /// non-structural. What comes from the items is left out, since the list is passed on.
    fn captured_by_loop(
        &mut self,
        symbol: SymbolId,
        function: &FunctionSymbol,
        env: &Env,
    ) -> Taint {
        if !self.unrolling.insert(symbol) {
            return Taint::new();
        }
        let body = self.value_of(function.body, env, FIELDS_DEPTH);
        self.unrolling.remove(&symbol);
        derived(body.taint)
            .into_iter()
            .filter(|entry| entry.loop_root.iter().all(|(callee, _)| *callee != symbol))
            .collect()
    }

    /// The fields that a struct update takes from the value that it updates (`...base`), which
    /// are laid out in the initializer's tail, with what each is: the field of that name of the
    /// value, as a field access on it would read it. Sorted by name.
    fn tail_fields(
        &mut self,
        initializer: &StructInitializer,
        env: &Env,
        depth: usize,
    ) -> Vec<(String, Value)> {
        let Some(tail) = &initializer.tail else {
            return Vec::new();
        };
        // The tail is what's left of the value after the fields that are written, or all of it
        let base = match self.db.hir(tail.value) {
            Hir::FieldAccess(access) if is_rest_step(&access.name) => access.value,
            _ => tail.value,
        };
        let base_value = self.value_of(base, env, depth);
        let is_struct = self
            .db
            .hir_type(base)
            .is_none_or(|ty| may_be_struct(self.db, ty));
        let mut names: Vec<String> = field_paths(self.db, initializer.ty)
            .into_keys()
            .filter(|name| initializer.fields.iter().all(|field| field.name != *name))
            .collect();
        names.sort();
        let base_paths = value_type(self.db, base)
            .map(|ty| field_paths(self.db, ty))
            .unwrap_or_default();
        names
            .into_iter()
            .map(|name| {
                let steps = base_paths.get(&name).map(|path| &path[..]);
                let positions = (&self.positions_of, steps);
                let field_value = read_field(&base_value, &name, is_struct, true, positions);
                (name, field_value)
            })
            .collect()
    }

    /// What a value has where the path leads in the layout of its type: a struct's fields are
    /// read by name and a pair's parts by position, each as an access would read it (see
    /// `read_field`), so what isn't resolved is one of everything that the value holds.
    fn value_at(&self, mut value: Value, mut ty: Option<TypeId>, mut path: &[TypePath]) -> Value {
        while let Some(&step) = path.first() {
            if let Some((name, length, field_type)) =
                ty.and_then(|ty| struct_field_at(self.db, ty, path))
            {
                let positions = (&self.positions_of, Some(&path[..length]));
                value = read_field(&value, &name, true, true, positions);
                ty = field_type;
                path = &path[length..];
                continue;
            }
            let name = match step {
                TypePath::First => "first",
                TypePath::Rest => "rest",
            };
            let positions = (&self.positions_of, Some(&path[..1]));
            value = read_field(&value, name, false, true, positions);
            ty = ty.and_then(|ty| match types_at(self.db, ty, &[step], &[]).0[..] {
                [part] => Some(part),
                _ => None,
            });
            path = &path[1..];
        }
        value
    }

    /// The value of a block: the union of its exit values — the values of its `return`
    /// statements and its final body. Returns inside conditionals are conditional exits, so
    /// their flows are non-structural: which exit is taken depends on the condition.
    fn block_value(&mut self, block: &Block, env: &Env, depth: usize) -> Value {
        let mut exits = Vec::new();
        // Whether an earlier statement can return from the function: then the final body is
        // only the result on the paths that didn't return, so its flows are conditional too.
        let mut may_return = false;
        for statement in block.reachable_statements() {
            match statement {
                Statement::Return(hir, _) => exits.push(self.value_of(*hir, env, depth)),
                Statement::If(statement) => {
                    self.exits_of(statement.then, env, depth, &mut exits);
                    may_return |= control_may_return(self.db, statement.then);
                }
                Statement::Control(statement) => {
                    self.exits_of(statement.hir, env, depth, &mut exits);
                    may_return |= statement.may_return;
                }
                _ => {}
            }
        }
        if let Some(body) = block.reachable_body() {
            let body_value = self.value_of(body, env, depth);
            if !may_return && exits.is_empty() {
                return body_value;
            }
            exits.push(body_value);
        }
        // Nothing can leave before a lone unconditional `return`, so it's the block's value
        if !may_return && exits.len() == 1 {
            return exits.remove(0);
        }
        Value::join(exits)
    }

    /// The values of every `return` reachable inside the node, looking through nested blocks and
    /// `if` chains. All of them are conditional exits, so they're joined by the caller.
    fn exits_of(&mut self, hir: HirId, env: &Env, depth: usize, exits: &mut Vec<Value>) {
        match self.db.hir(hir) {
            Hir::Block(block) => {
                for statement in block.reachable_statements() {
                    match statement {
                        Statement::Return(hir, _) => {
                            exits.push(self.value_of(*hir, env, depth.saturating_sub(1)));
                        }
                        Statement::If(statement) => {
                            self.exits_of(statement.then, env, depth.saturating_sub(1), exits);
                        }
                        Statement::Control(statement) => {
                            self.exits_of(statement.hir, env, depth.saturating_sub(1), exits);
                        }
                        _ => {}
                    }
                }
            }
            Hir::If(_, then, else_, _) => {
                for branch in [*then, *else_] {
                    self.exits_of(branch, env, depth.saturating_sub(1), exits);
                }
            }
            _ => {}
        }
    }

    /// Records what a struct in output position holds that isn't a field written in its
    /// initializer (see `Asserted::synthetic`).
    fn push_synthetic(
        &mut self,
        hir: HirId,
        field: &str,
        value: &Value,
        instance: usize,
        region: usize,
        structure: bool,
    ) {
        self.asserted.push(Asserted {
            hir,
            field: field.to_string(),
            whole: Part {
                taint: value.taint.clone(),
                curried: value.curried,
                alternatives: value.alternatives.clone(),
            },
            parts: None,
            instance,
            paths: value.paths(),
            unknown: value.unknown,
            coin: None,
            identity: None,
            reads: None,
            built_from: Vec::new(),
            synthetic: true,
            kept: true,
            projections: self.projections.clone(),
            positions: self.positions.clone(),
            structure,
            from_cut: self.in_cut_args,
            via_arg: self.in_arg_walk,
            given: self.in_cut_args || self.in_unseen_args,
            region,
            enclosing: self.enclosing.clone(),
            fallback_srcloc: self.fallback_srcloc(hir),
        });
    }

    /// Walks the structure of the output conditions, recording the taint of every struct field
    /// in output position and following calls, bindings and field accesses to the conditions
    /// they build. `region` is the branch region the node is constructed in; `structure` is
    /// false once the walk is looking inside more than is output (the fallback that walks a
    /// whole base), whose candidates are uses only, never bindings.
    /// Walk every value a expression can `return` from the function: the values of `return`
    /// statements in any block inside it, looking through if-expressions and casts. Used for
    /// returns hidden inside a let or expression statement, whose value the output walk would
    /// otherwise never see. Anything that can't be followed is walked whole, uses only.
    fn walk_output(&mut self, hir: HirId, env: &Env, region: usize, structure: bool) {
        let shape = self.shape.clone();
        let in_cast = self.in_cast;
        let in_const = self.in_const;
        rue_types::grow_stack(|| self.walk_output_inner(hir, env, region, structure));
        self.in_const = in_const;
        self.in_cast = in_cast;
        self.read_as.clear();
        self.shape = shape;
    }

    /// Walk a node that has the same value as the one it's reached from, which is read as the types.
    fn walk_same(
        &mut self,
        read_as: &[ReadAs],
        hir: HirId,
        env: &Env,
        region: usize,
        structure: bool,
    ) {
        self.read_as = read_as.to_vec();
        self.walk_output(hir, env, region, structure);
    }

    /// Remembers that the value being walked has the type. If it's read as another one, that's a
    /// cast, whether or not there's a node for it.
    fn see_type(&mut self, read_as: &mut Vec<ReadAs>, ty: TypeId) {
        let ty = resolved_type(self.db, ty);
        if read_as.iter().any(|outer| {
            outer.path.is_empty() && outer.from.is_empty() && self.is_same_type(outer.ty, ty)
        }) {
            return;
        }
        let elements = self.elements;
        let hides_condition = *self
            .hides_condition
            .entry(ty)
            .or_insert_with(|| hides_condition(self.db, ty, elements));
        if hides_condition {
            for outer in read_as.iter().filter(|outer| outer.from.is_empty()) {
                self.casts.insert((outer.ty, outer.path.clone(), ty));
                self.in_cast = true;
            }
        }
        read_as.push(ReadAs {
            ty,
            path: Vec::new(),
            from: Vec::new(),
        });
    }

    /// What a part of a value is read as, given what the value is: the same part of each type. It's
    /// only needed if the value's own type doesn't say what's in it, such as a list of a generic
    /// function's `T`, or that the part can be a condition, such as a tuple that starts with an atom,
    /// since the types are compared as a whole otherwise. If only a part of the value
    /// is read as the type, such as the rest of a list, they weren't compared.
    fn read_part(
        &mut self,
        read_as: &[ReadAs],
        ty: Option<TypeId>,
        path: &[TypePath],
    ) -> Vec<ReadAs> {
        if read_as.is_empty() {
            return Vec::new();
        }
        let elements = self.elements;
        let opaque = self.in_cast
            && ty.is_none_or(|ty| {
                *self
                    .opaque
                    .entry(ty)
                    .or_insert_with(|| is_opaque(self.db, ty, elements))
                    || types_at(self.db, ty, path, elements)
                        .0
                        .iter()
                        .any(|&part| holds_inline_condition(self.db, part))
            });
        let own = ty.map(|ty| resolved_type(self.db, ty));
        // What a recursive function adds to a list may come after what the calls inside of it add
        let any_cell = !self.visiting.is_empty();
        let mut parts = Vec::new();
        'types: for outer in read_as {
            // The parts were already checked to be the ones that the value's own type has
            if outer.from.is_empty()
                && (outer.path.is_empty()
                    && own.is_some_and(|own| self.is_same_type(outer.ty, own))
                    || !path.is_empty() && !opaque)
            {
                continue;
            }
            let mut part = outer.clone();
            let mut from = outer.from.iter().copied().peekable();
            let mut path = path;
            while let Some((&step, rest)) = path.split_first() {
                if any_cell && step == TypePath::First {
                    while from.next_if_eq(&TypePath::Rest).is_some() {}
                }
                match from.next() {
                    Some(read) if read != step => continue 'types,
                    Some(_) => path = rest,
                    None => break,
                }
            }
            part.from = from.collect();
            for &step in path {
                // The rest of a long list has the same type as the list
                let is_long = part.path.len() >= SPINE_DEPTH
                    && part.path[part.path.len() - SPINE_DEPTH..]
                        .iter()
                        .all(|&step| step == TypePath::Rest);
                if step == TypePath::First || !is_long {
                    part.path.push(step);
                }
            }
            parts.push(part);
        }
        parts
    }

    /// What a value is read as, given what one of its fields is. The length of a value isn't a part
    /// of it.
    fn read_whole(read_as: &[ReadAs], field: &FieldKind) -> Vec<ReadAs> {
        let FieldKind::Path(path) = field else {
            return Vec::new();
        };
        read_as
            .iter()
            .map(|part| {
                let mut whole = part.clone();
                whole.from.splice(0..0, path.iter().copied());
                whole
            })
            .collect()
    }

    /// Whether the types are the same, however many times they were allocated (see `same_type`).
    fn is_same_type(&mut self, a: TypeId, b: TypeId) -> bool {
        a == b
            || *self
                .same_types
                .entry((a, b))
                .or_insert_with(|| same_type(self.db, a, b))
    }

    /// Walk a node in an output position of its own.
    fn walk_as(&mut self, shape: Rc<Shape>, hir: HirId, env: &Env, region: usize, structure: bool) {
        let saved_item = self.in_list_item;
        let mut structure = structure;
        let shape = match &*shape {
            Shape::Item => {
                self.in_list_item = true;
                Rc::new(Shape::Unknown)
            }
            Shape::Mixed => {
                self.note_mixed(hir, env, region, structure);
                structure = false;
                Rc::new(Shape::Unknown)
            }
            // What's read as an atom isn't a condition either, whatever is cast to it
            Shape::Data | Shape::Atom | Shape::Nil => {
                structure = false;
                Rc::new(Shape::Unknown)
            }
            _ => shape,
        };
        let saved = std::mem::replace(&mut self.shape, shape);
        self.walk_output(hir, env, region, structure);
        self.shape = saved;
        self.in_list_item = saved_item;
    }

    fn walk_output_inner(&mut self, hir: HirId, env: &Env, region: usize, structure: bool) {
        // Only kept through the bindings between a field access and the call it reads
        let cut_field = self.cut_field.take();
        let mut read_as = std::mem::take(&mut self.read_as);
        if let Some(ty) = self.db.hir_type(hir) {
            self.see_type(&mut read_as, ty);
        }
        self.steps += 1;
        if self.steps > STEP_BUDGET {
            self.budget_exceeded = true;
            return;
        }
        // Remember the most recent user-code node, so a finding whose own node is synthesized
        // (a `for` loop's recursive call) is reported where the user wrote the code, not where
        // a standard-library body happened to be walked last.
        if let Some(srcloc) = self.db.hir_srcloc(hir)
            && matches!(srcloc.source.kind, SourceKind::File(_))
        {
            self.last_srcloc = Some(srcloc.clone());
        }
        // Position, not syntax: a list or pair reached in item position is data on chain — an
        // item that is itself a list or pair is read as a condition whose opcode is its first
        // element — however it was written (a call result, an if branch, a let binding, a
        // union-typed parameter). The whole subtree is walked without output structure.
        let is_built = match self.db.hir(hir) {
            // `[...list]` is the list
            Hir::List(list) => list.nil_terminated || list.items.len() > 1,
            node => matches!(node, Hir::Pair(..)),
        };
        let is_list = self.in_list_item && (is_built || is_list_typed(self.db, hir));
        if structure && is_list && !is_built {
            self.note_list_item(hir, env, region, &read_as);
        }
        let structure = structure && !is_list;
        // The position is a list in one of the types of a union, but the value is a tuple of another one
        // of them, or it's cast to a struct that is. What's in it is recorded here instead.
        let is_other_tuple = structure && !self.in_list_item && self.is_other_tuple(hir, &read_as);
        if is_other_tuple {
            self.note_reached(hir, env, region, structure, &read_as);
            self.projecting += 1;
        }
        // What a field is read from isn't the item that the field is (see `field_base`): each
        // struct on the way in is what one of the pending reads reads from. A list or a pair
        // isn't counted, since a loop reads each item of its list as the first one: every
        // struct in it is one that the field may be read from.
        let field_base = self.field_base;
        if matches!(self.db.hir(hir), Hir::Struct(_)) {
            self.field_base = field_base.saturating_sub(1);
        }
        match self.db.hir(hir) {
            Hir::List(list) => {
                let list_type = self.db.hir_type(hir);
                // What the list is output as, which is a tuple or a struct if it's cast to one
                let mut output = match &*self.shape {
                    // It's the tuple, unless it's cast to the struct
                    Shape::Either(pair, _) if !self.is_cast_to(hir, &read_as, Some(true)) => {
                        pair.clone()
                    }
                    _ => self.shape.clone(),
                };
                let is_reshaped = match &*output {
                    Shape::Struct(_) => true,
                    Shape::Either(..) => self.is_cast_to(hir, &read_as, Some(true)),
                    _ => false,
                };
                if is_reshaped {
                    self.note_reshaped(hir, env, region, structure, &read_as);
                    self.projecting += 1;
                }
                for (index, &item) in list.items.iter().enumerate() {
                    // An item that is a pair with an atom first is a condition whose opcode
                    // is that atom — a `(1, AggSigMe { .. })` item outputs as a Remark whose
                    // memo holds the signature, which signs nothing. Its rest is arguments,
                    // data rather than conditions, so nothing inside it binds. The same
                    // holds for an item that is itself a list: on chain a nested list element
                    // is read as a condition whose opcode is its first element, so a
                    // signature wrapped in one signs nothing either. The last item of a list
                    // that does not end in nil is the spread value instead: its elements are
                    // spliced into this list as items of their own, so it stays output
                    // structure whatever it is — a spread reference to a signed list keeps
                    // its signatures binding, and a spread list's own items are checked when
                    // it is walked.
                    let spread = !list.nil_terminated && index + 1 == list.items.len();
                    // What's in a tuple isn't an item, even if it's written as a list. A tuple or a
                    // struct in it can still be a condition itself, whose arguments don't bind, so
                    // what it passes through is only recorded.
                    let is_part = !spread
                        && matches!(&*output, Shape::Pair(first, _)
                            if matches!(&**first, Shape::List | Shape::Mixed));
                    let is_inner = !spread
                        && !is_part
                        && matches!(&*output, Shape::Pair(first, _) if holds_list(first));
                    let item_structure = structure
                        && (spread
                            || is_part
                            || (!pair_opens_with_atom(self.db, item)
                                && !is_list_node(self.db, item)
                                && !is_list_typed(self.db, item)));
                    let saved = self.in_list_item;
                    // A spread value is the list's tail, not an item: its own elements are
                    // items and are marked when it is walked.
                    self.in_list_item = !spread && !is_part;
                    let (part, rest) = match &*output {
                        Shape::Pair(first, rest) => (first.clone(), rest.clone()),
                        Shape::Struct(_) => (Rc::new(Shape::Data), output.clone()),
                        _ => (Rc::new(Shape::Unknown), Rc::new(Shape::List)),
                    };
                    let inner = part.clone();
                    let shape = match (&*output, &*part) {
                        (Shape::Pair(..) | Shape::Struct(_), _) if spread => output,
                        _ if spread => Rc::new(Shape::List),
                        _ if is_part => part,
                        (_, Shape::Mixed) => part,
                        (_, Shape::Data | Shape::Atom | Shape::Nil) => Rc::new(Shape::Data),
                        _ => Rc::new(Shape::Unknown),
                    };
                    output = rest;
                    let mut path = vec![TypePath::Rest; index];
                    path.extend((!spread).then_some(TypePath::First));
                    self.read_as = self.read_part(&read_as, list_type, &path);
                    if structure
                        && !spread
                        && !matches!(self.db.hir(item), Hir::List(_) | Hir::Pair(..))
                        && is_list_typed(self.db, item)
                    {
                        let item_as: Vec<ReadAs> = read_as
                            .iter()
                            .cloned()
                            .map(|mut part| {
                                part.path.extend(&path);
                                part
                            })
                            .collect();
                        self.note_list_item(item, env, region, &item_as);
                    }
                    let positions = self.positions.len();
                    if spread {
                        self.positions
                            .extend(std::iter::repeat_n(Position::Rest, index));
                    }
                    if is_inner {
                        let item_as = self.read_as.clone();
                        let saved_shape = std::mem::replace(&mut self.shape, inner);
                        self.in_list_item = false;
                        self.note_reached(item, env, region, structure, &item_as);
                        self.shape = saved_shape;
                        self.in_list_item = true;
                        self.projecting += 1;
                    }
                    self.walk_as(shape, item, env, region, item_structure);
                    if is_inner {
                        self.projecting -= 1;
                    }
                    self.positions.truncate(positions);
                    self.in_list_item = saved;
                }
                if is_reshaped {
                    self.projecting -= 1;
                }
            }
            Hir::Pair(first, rest) => {
                // A list item that is a pair whose first element is an atom is a condition
                // written with its opcode inline: the rest is the condition's arguments —
                // data, not conditions — so a signature inside the rest signs nothing and
                // binds nothing. Reached through bindings, calls, if-expressions and casts,
                // this catches what the syntactic check in the `List` arm cannot see. Outside
                // a list item the rule does not apply: an entrypoint returning a tuple keeps
                // its conditions in the tuple's rest, and the lint's model treats conditions
                // nested anywhere in the return type as output (see `condition_elements`).
                let rest_structure = structure && !(self.in_list_item && is_atom(self.db, *first));
                // A cons cell — a pair whose type is a list — holds list items in its first
                // element and its rest, so the rule above applies inside both. List literals
                // lower as cons chains as often as as `List` nodes, and synthesized cons
                // cells often carry no type of their own, so the mark propagates down the
                // chain rather than being re-derived at each cell.
                let saved = self.in_list_item;
                let unknown = Rc::new(Shape::Unknown);
                let shape = match &*self.shape {
                    Shape::Either(pair, _) => pair.clone(),
                    _ => self.shape.clone(),
                };
                // A pair cast to a struct: the fields can't be told apart here
                if matches!(&*self.shape, Shape::Struct(_) | Shape::Either(..)) {
                    self.note_reshaped(hir, env, region, structure, &read_as);
                }
                let structure = structure && !matches!(&*shape, Shape::Struct(_));
                let rest_structure = rest_structure && structure;
                let (cons, first_shape, rest_shape) = match &*shape {
                    Shape::List => (true, unknown, Rc::new(Shape::List)),
                    Shape::Pair(first, rest) => (false, first.clone(), rest.clone()),
                    // A struct output through a cast, or a position whose shape isn't known
                    _ if is_list_typed(self.db, hir) => (true, unknown, Rc::new(Shape::List)),
                    _ => (false, unknown.clone(), unknown),
                };
                if cons {
                    // The first element of a cons cell is an item; the rest is still the
                    // list, and marks its own first element when it is walked.
                    self.in_list_item = true;
                }
                let ty = self.db.hir_type(hir);
                self.read_as = self.read_part(&read_as, ty, &[TypePath::First]);
                self.positions.push(Position::Field("first".to_string()));
                self.walk_as(first_shape, *first, env, region, structure);
                self.positions.pop();
                self.in_list_item = saved;
                self.read_as = self.read_part(&read_as, ty, &[TypePath::Rest]);
                self.positions.push(Position::Rest);
                self.walk_as(rest_shape, *rest, env, region, rest_structure);
                self.positions.pop();
                self.in_list_item = saved;
            }
            Hir::Struct(initializer) => {
                let paths = field_paths(self.db, initializer.ty);
                if matches!(
                    &*self.shape,
                    Shape::Struct(_) | Shape::Pair(..) | Shape::Either(..)
                ) {
                    self.note_reshaped(hir, env, region, structure, &read_as);
                }
                let instance = self.asserted.len();
                // An argument that's a part of a spread field (`Make = 51 { ...args: Payment }`)
                // is read out of the field, since the chain sees the same condition either way
                for (index, slot) in [&FIRST_ARGUMENT[..], &SECOND_ARGUMENT[..]]
                    .into_iter()
                    .enumerate()
                {
                    let around = paths
                        .iter()
                        .filter(|(_, path)| path.len() < slot.len() && slot.starts_with(path))
                        .max_by_key(|(_, path)| path.len());
                    let Some((name, path)) = around else {
                        continue;
                    };
                    let written = initializer.fields.iter().find(|field| field.name == *name);
                    let (field_value, ty) = if let Some(field) = written {
                        (
                            self.value_of(field.value, env, FIELDS_DEPTH),
                            value_type(self.db, field.value),
                        )
                    } else {
                        let taken = self
                            .tail_fields(initializer, env, FIELDS_DEPTH)
                            .into_iter()
                            .find(|(taken, _)| taken == name);
                        let Some((_, field_value)) = taken else {
                            continue;
                        };
                        (field_value, None)
                    };
                    let part = self.value_at(field_value, ty, &slot[path.len()..]);
                    self.push_synthetic(
                        hir,
                        ARGUMENT_INSIDE[index],
                        &part,
                        instance,
                        region,
                        structure,
                    );
                }
                for field in &initializer.fields {
                    let field_value = self.value_of(field.value, env, FIELDS_DEPTH);
                    let parts = self.preimage_parts(field.value, env);
                    let coin = self.coin_parts(field.value, env);
                    // Only for the slots that `unchecked_recreate` reads them from
                    let slot = paths.get(&field.name).map(Vec::as_slice);
                    let mut steps = PREIMAGE_STEPS;
                    let (identity, reads) = if slot == Some(&FIRST_ARGUMENT[..]) {
                        self.identity_reads(field.value, env, &mut steps)
                    } else {
                        (None, None)
                    };
                    let built_from = if slot == Some(&SECOND_ARGUMENT[..]) {
                        let mut steps = BUILT_STEPS;
                        let mut held: Vec<u64> = self
                            .built_from(field.value, env, &mut steps)
                            .into_iter()
                            .collect();
                        held.sort_unstable();
                        held
                    } else {
                        Vec::new()
                    };
                    self.asserted.push(Asserted {
                        hir,
                        field: field.name.clone(),
                        whole: Part {
                            taint: field_value.taint.clone(),
                            curried: field_value.curried,
                            alternatives: field_value.alternatives.clone(),
                        },
                        parts,
                        instance,
                        paths: field_value.paths(),
                        unknown: field_value.unknown,
                        coin,
                        identity,
                        reads,
                        built_from,
                        synthetic: false,
                        kept: true,
                        projections: self.projections.clone(),
                        positions: self.positions.clone(),
                        structure,
                        from_cut: self.in_cut_args,
                        via_arg: self.in_arg_walk,
                        given: self.in_cut_args || self.in_unseen_args,
                        region,
                        enclosing: self.enclosing.clone(),
                        fallback_srcloc: self.fallback_srcloc(hir),
                    });
                    if !field_value.taint.is_empty() || field_value.unknown {
                        self.candidates.push(Candidate {
                            hir,
                            field: field.name.clone(),
                            field_hir: field.value,
                            taint: field_value.taint,
                            unknown: field_value.unknown,
                            in_cast: self.in_cast,
                            region,
                            structure,
                            from_cut: self.in_cut_args,
                            via_arg: self.in_arg_walk,
                            projections: self.projections.clone(),
                            positions: self.positions.clone(),
                            cut_stack: self.cut_stack.clone(),
                            enclosing: self.enclosing.clone(),
                            fallback_srcloc: self.fallback_srcloc(hir),
                        });
                    }
                    // Looked inside for conditions of its own: a struct that isn't a condition
                    // (a `Morph`, or a returned struct holding a conditions field) can hold
                    // conditions in its fields. The struct itself encloses them, so a condition
                    // nested inside a condition's fields is data and binds nothing.
                    self.enclosing
                        .push((hir, self.in_list_item && field_base == 0));
                    let saved = self.in_list_item;
                    let path = paths.get(&field.name);
                    let shape = match &*self.shape {
                        // A struct output as a list lays its fields out as the list's items, and a
                        // last field that isn't nil-terminated as the rest of the list. In a tree,
                        // a field can also be only a part of an item, such as the memo of a Remark.
                        Shape::List | Shape::Unknown if !path.is_some_and(|path| is_cell(path)) => {
                            Rc::new(Shape::Data)
                        }
                        Shape::List
                            if path.and_then(|path| path.last()) == Some(&TypePath::First) =>
                        {
                            self.in_list_item = true;
                            Rc::new(Shape::Unknown)
                        }
                        Shape::List => Rc::new(Shape::List),
                        // A union of a list and a struct: a struct with other fields may be
                        // cast to the list
                        Shape::Either(_, fields)
                            if !fields.keys().any(|(_, name)| *name == field.name) =>
                        {
                            Rc::new(Shape::Data)
                        }
                        Shape::Struct(fields) | Shape::Either(_, fields) => path.map_or_else(
                            || Rc::new(Shape::Data),
                            |path| slot_shape(fields, path, &field.name),
                        ),
                        // A struct cast to a pair, laid out as something else
                        Shape::Pair(..) => Rc::new(Shape::Data),
                        _ => Rc::new(Shape::Unknown),
                    };
                    if let Some(path) = path {
                        let ty = Some(initializer.ty);
                        self.read_as = self.read_part(&read_as, ty, path);
                    }
                    self.positions.push(Position::Field(field.name.clone()));
                    self.walk_as(shape, field.value, env, region, structure);
                    self.positions.pop();
                    self.in_list_item = saved;
                    self.enclosing.pop();
                }
                if let Some(tail) = &initializer.tail {
                    let tail_value = self.value_of(tail.value, env, FIELDS_DEPTH);
                    self.asserted.push(Asserted {
                        hir,
                        field: "(spread)".to_string(),
                        whole: Part {
                            taint: tail_value.taint.clone(),
                            curried: tail_value.curried,
                            alternatives: tail_value.alternatives.clone(),
                        },
                        parts: None,
                        instance,
                        // What's left of a struct isn't a field of it
                        paths: {
                            let mut tail_value = tail_value.clone();
                            tail_value.clear_pure();
                            tail_value.paths()
                        },
                        unknown: tail_value.unknown,
                        coin: None,
                        identity: None,
                        reads: None,
                        built_from: Vec::new(),
                        synthetic: false,
                        kept: true,
                        projections: self.projections.clone(),
                        positions: self.positions.clone(),
                        structure,
                        from_cut: self.in_cut_args,
                        via_arg: self.in_arg_walk,
                        given: self.in_cut_args || self.in_unseen_args,
                        region,
                        enclosing: self.enclosing.clone(),
                        fallback_srcloc: self.fallback_srcloc(hir),
                    });
                    // Each field that the struct takes from the value it updates, by name: the
                    // amount of `CreateCoin { ...template, puzzle_hash }` is `template.amount`
                    let base = match self.db.hir(tail.value) {
                        Hir::FieldAccess(access) if is_rest_step(&access.name) => access.value,
                        _ => tail.value,
                    };
                    for (name, field_value) in self.tail_fields(initializer, env, FIELDS_DEPTH) {
                        self.push_synthetic(hir, &name, &field_value, instance, region, structure);
                        // The amount that's taken from the value that's updated is built from
                        // what's written for it there
                        let is_amount =
                            paths.get(&name).map(Vec::as_slice) == Some(&SECOND_ARGUMENT[..]);
                        if is_amount
                            && let Some((field, constant)) = self.resolve_field(base, &name)
                        {
                            let mut steps = BUILT_STEPS;
                            let saved = self.in_const;
                            self.in_const |= constant;
                            let mut held: Vec<u64> = self
                                .built_from(field, env, &mut steps)
                                .into_iter()
                                .collect();
                            self.in_const = saved;
                            held.sort_unstable();
                            if let Some(record) = self.asserted.last_mut() {
                                record.built_from = held;
                            }
                        }
                    }
                    if !tail_value.taint.is_empty() || tail_value.unknown {
                        self.candidates.push(Candidate {
                            hir,
                            field: "(spread)".to_string(),
                            field_hir: tail.value,
                            taint: tail_value.taint,
                            unknown: tail_value.unknown,
                            in_cast: self.in_cast,
                            region,
                            structure,
                            from_cut: self.in_cut_args,
                            via_arg: self.in_arg_walk,
                            projections: self.projections.clone(),
                            positions: self.positions.clone(),
                            cut_stack: self.cut_stack.clone(),
                            enclosing: self.enclosing.clone(),
                            fallback_srcloc: self.fallback_srcloc(hir),
                        });
                    }
                    self.enclosing
                        .push((hir, self.in_list_item && field_base == 0));
                    // Only a list has a tail, which is what comes after each of the fields
                    let path = vec![TypePath::Rest; initializer.fields.len()];
                    let tail_as = self.read_part(&read_as, Some(initializer.ty), &path);
                    let written = initializer.fields.iter().map(|field| field.name.clone());
                    self.positions.push(Position::Tail(written.collect()));
                    // A field that isn't written is read from the value that's updated, which
                    // is as much what a pending read reads from as this struct is
                    self.field_base = field_base;
                    self.walk_same(&tail_as, tail.value, env, region, structure);
                    self.positions.pop();
                    self.enclosing.pop();
                }
            }
            Hir::FieldAccess(access) => {
                let noted = matches!(access.kind, FieldKind::Path(_))
                    && self.note_solution_passthrough(hir, env, region, structure, &read_as);
                if noted {
                    self.projecting += 1;
                }
                let saved_unresolved = std::mem::replace(&mut self.unresolved, false);
                let position = (self.shape.clone(), self.in_list_item);
                // A field of a constructor or binding is followed to the field's value; anything
                // else is walked whole, which can only look inside more than is output, so what
                // it finds are uses only, never bindings.
                match self.resolve_field(access.value, &access.name) {
                    Some((field, constant)) => {
                        let saved = self.in_const;
                        self.in_const |= constant;
                        self.walk_same(&read_as, field, env, region, structure);
                        self.in_const = saved;
                    }
                    None => match Some(())
                        // Not inside of a body that's walked whole for what it uses (see
                        // `rewalking`): nothing binds there, and a callee that's walked by
                        // one field would be walked whole again for each of its own reads of
                        // another field, twice at every level of a chain of such functions.
                        // The call is walked whole instead, once.
                        .filter(|()| self.rewalking.is_empty())
                        .and_then(|()| self.call_result_field(access.value, &access.name, env))
                    {
                        // A field of a call's result: walk just that field of the struct the
                        // callee returns, in the callee's environment, so a signature or an
                        // assertion inside the helper still binds.
                        Some((fields, callee_env, symbol, call, constant)) => {
                            if self.visiting.insert(symbol) {
                                // The callee's return paths are walked in a body region of
                                // their own, pushed on the body stack like a direct call's
                                // body: a recursive cut inside them scopes its exit check to
                                // this region instead of falling back to the cut's own region.
                                // The region is transparent, so bindings attribute to the
                                // field access exactly as if the paths were walked in it.
                                //
                                // Another field of the same call's result, read in the same
                                // region, is walked in the regions of this one: the call
                                // returns by one path, so what one field holds on a path is
                                // output along with what the other holds on that path, and
                                // with nothing that either holds on another.
                                let raising: Vec<bool> = (fields.iter())
                                    .map(|(field, ..)| always_raises(self.db, *field, EXIT_DEPTH))
                                    .collect();
                                let key = (call, env.last().map(|frame| frame.id), region);
                                let (body_region, path_regions) = match self.field_regions.get(&key)
                                {
                                    Some((body_region, path_regions))
                                        if path_regions.len() == fields.len() =>
                                    {
                                        (*body_region, path_regions.clone())
                                    }
                                    _ => {
                                        let body_region =
                                            self.child_region(region, None, false, false);
                                        self.regions[body_region].transparent = true;
                                        // Several return paths (early returns, an
                                        // if-expression body): each is walked in a sibling
                                        // region, so a signature on one path doesn't cover
                                        // the others — the group's must-set is the
                                        // intersection, so a use after the call is covered
                                        // only when every path binds it.
                                        let group = self.regions.len();
                                        let path_regions: Vec<usize> = if fields.len() == 1 {
                                            vec![body_region]
                                        } else {
                                            (raising.iter())
                                                .map(|&raising| {
                                                    self.child_region(
                                                        body_region,
                                                        Some(group),
                                                        false,
                                                        raising,
                                                    )
                                                })
                                                .collect()
                                        };
                                        let regions = (body_region, path_regions.clone());
                                        self.field_regions.insert(key, regions);
                                        (body_region, path_regions)
                                    }
                                };
                                // A path only fails the spend for sure if every field that's
                                // read from it raises there
                                if fields.len() > 1 {
                                    for (&path_region, &raising) in
                                        path_regions.iter().zip(&raising)
                                    {
                                        self.regions[path_region].raising &= raising;
                                    }
                                }
                                self.body_stack.push((symbol, body_region));
                                self.loop_fields.push((
                                    symbol,
                                    access.name.clone(),
                                    callee_env.clone(),
                                ));
                                let field = Position::Field(access.name.clone());
                                self.sites.push(call);
                                self.enter_loop(symbol, body_region, Some(field));
                                for ((field, others, written), path_region) in
                                    fields.into_iter().zip(path_regions)
                                {
                                    // The call is inside of a const expression, or what it
                                    // returns on this path is
                                    let saved = self.in_const;
                                    self.in_const |= constant || written;
                                    self.walk_same(
                                        &read_as,
                                        field,
                                        &callee_env,
                                        path_region,
                                        structure,
                                    );
                                    self.in_const = saved;
                                    self.read_other_fields(
                                        symbol,
                                        &others,
                                        &callee_env,
                                        path_region,
                                    );
                                }
                                self.exit_loop(symbol);
                                self.sites.pop();
                                self.loop_fields.pop();
                                self.body_stack.pop();
                                self.visiting.remove(&symbol);
                            } else {
                                self.unresolved = true;
                                self.field_base += 1;
                                self.walk_output(access.value, env, region, false);
                                self.field_base -= 1;
                            }
                        }
                        None => {
                            // A field of a parameter (`ps.first`): the parameter holds the
                            // argument it was called with, so follow the argument's field
                            // precisely, keeping the structure flag — a signature inside an
                            // argument still binds. Anything unresolvable falls back to walking
                            // the base whole, uses only.
                            if !self.walk_param_field(
                                &read_as,
                                access.value,
                                (&access.name, &access.kind),
                                env,
                                region,
                                structure,
                                CALLEE_DEPTH,
                            ) {
                                // What a field of what's read is read from isn't output itself
                                let mut whole = match &cut_field {
                                    Some(outer) => outer.whole.clone(),
                                    None => structure.then(Vec::new),
                                };
                                if let Some(names) = &mut whole {
                                    names.push(access.name.clone());
                                }
                                self.cut_field = Some(CutField {
                                    name: access.name.clone(),
                                    is_elsewhere: false,
                                    whole,
                                });
                                let whole = Self::read_whole(&read_as, &access.kind);
                                self.field_base += 1;
                                self.walk_same(&whole, access.value, env, region, false);
                                self.field_base -= 1;
                                self.cut_field = None;
                                self.unresolved = true;
                            }
                        }
                    },
                }
                let unresolved = std::mem::replace(&mut self.unresolved, saved_unresolved);
                if noted {
                    self.projecting -= 1;
                } else if unresolved && matches!(access.kind, FieldKind::Path(_)) {
                    (self.shape, self.in_list_item) = position;
                    self.note_reached(hir, env, region, structure, &read_as);
                }
            }
            Hir::Reference(symbol) => match self.db.symbol(*symbol) {
                Symbol::Binding(binding) => {
                    let saved = self.in_binding_value;
                    self.in_binding_value = true;
                    self.cut_field = cut_field;
                    self.see_type(&mut read_as, binding.value.ty);
                    if structure && self.projecting == 0 {
                        self.whole_refs.entry(*symbol).or_default().insert(hir);
                    }
                    self.via.push(*symbol);
                    self.walk_same(&read_as, binding.value.hir, env, region, structure);
                    self.via.pop();
                    self.in_binding_value = saved;
                }
                Symbol::Constant(constant) => {
                    self.walk_same(&read_as, constant.value.hir, env, region, structure);
                }
                Symbol::Parameter(parameter) => {
                    self.see_type(&mut read_as, parameter.ty);
                    // A parameter in output position holds the arguments it was called with:
                    // walk them in the caller's context, so conditions passed to a helper as
                    // an argument are examined. The callee is removed from `visiting` while
                    // its arguments are walked: a call in an argument is evaluated before the
                    // call, not inside the body, so it isn't recursion.
                    // Only a reference in true output position counts as evidence that the
                    // callee outputs the parameter: not inside a condition's fields, which
                    // are data — a signature that only ever lands in a Remark memo signs
                    // nothing.
                    if structure && !self.in_list_item && self.enclosing.is_empty() {
                        self.referenced_params[region].insert(*symbol);
                    }
                    if lookup_arg(env, *symbol).is_none() {
                        self.note_solution_passthrough(hir, env, region, structure, &read_as);
                    }
                    if let Some((args, frame)) = lookup_arg(env, *symbol) {
                        let visiting =
                            std::mem::replace(&mut self.visiting, frame.visiting.clone());
                        // Nor is it evaluated inside of the calls that led to the body
                        let sites = self.sites.split_off(frame.sites.min(self.sites.len()));
                        let saved = self.in_arg_walk;
                        self.in_arg_walk = true;
                        if structure && self.projecting == 0 {
                            self.whole_refs.entry(*symbol).or_default().insert(hir);
                        }
                        self.via.push(*symbol);
                        for arg in args {
                            self.walk_same(&read_as, arg, &frame.caller, region, structure);
                        }
                        self.via.pop();
                        self.in_arg_walk = saved;
                        self.sites.extend(sites);
                        self.visiting = visiting;
                    }
                    // Otherwise it's a value passed through from the solution, which the
                    // `passthrough_conditions` lint covers.
                }
                _ => {}
            },
            Hir::Cast(inner) => {
                self.cut_field = cut_field;
                let positions = self.positions.len();
                // A field can have the same name in another layout, but it's another part
                if cast_reinterprets(self.db, hir, *inner) {
                    self.positions.push(Position::Elsewhere);
                    if let Some(field) = &mut self.cut_field {
                        field.whole = None;
                        field.is_elsewhere = true;
                    }
                }
                self.walk_same(&read_as, *inner, env, region, structure);
                self.positions.truncate(positions);
            }
            Hir::If(_, then, else_, _) => {
                // The branches are sibling regions: a binding in one doesn't hold on the other's
                // paths, so their must-sets are intersected (see the module docs). A branch that
                // always raises fails the spend, so it doesn't dilute the intersection.
                let group = self.regions.len();
                let then_region = self.child_region(
                    region,
                    Some(group),
                    false,
                    always_raises(self.db, *then, EXIT_DEPTH),
                );
                let else_region = self.child_region(
                    region,
                    Some(group),
                    false,
                    always_raises(self.db, *else_, EXIT_DEPTH),
                );
                if self.regions[region].loop_body {
                    // The loop body's own `if` — the compiler-generated nil check that drives
                    // the iteration. One branch recurses into the loop, the other is the base
                    // case, which executes exactly once at the end on every run: a signature in
                    // it (a tail appended after a spread loop, say) is in the output on every
                    // path, so it covers uses in the iterating branch too. Tag the base case so
                    // `must_of` adds its bindings to the loop body's must-set.
                    let own = self
                        .loop_bodies
                        .last()
                        .filter(|body| body.region == region)
                        .map(|body| body.symbol);
                    let saved = std::mem::take(&mut self.cut_fired);
                    let saved_conditional = self.cut_conditional;
                    self.cut_conditional = false;
                    self.walk_same(&read_as, *then, env, then_region, structure);
                    let mut then_cut = std::mem::take(&mut self.cut_fired);
                    let then_fired = own.is_some_and(|own| then_cut.remove(&own));
                    let then_conditional = self.cut_conditional;
                    self.cut_conditional = false;
                    self.walk_same(&read_as, *else_, env, else_region, structure);
                    let mut else_cut = std::mem::replace(&mut self.cut_fired, saved);
                    let else_fired = own.is_some_and(|own| else_cut.remove(&own));
                    let else_conditional = self.cut_conditional;
                    self.cut_fired.extend(then_cut);
                    self.cut_fired.extend(else_cut);
                    self.cut_conditional =
                        saved_conditional || then_conditional || else_conditional;
                    if then_fired != else_fired {
                        // The branch that did not cut is the base case. Its bindings hold on
                        // every path through the loop only when the recursing branch outputs
                        // the recursive result unconditionally — a cut reached directly in
                        // output structure (a map loop's spread). A cut reached through a
                        // binding's value (a fold's accumulator) reaches the output only on
                        // the paths that reference the binding, so the base case's bindings
                        // must not be extended into the loop body's must-set. A fold with a filter
                        // outputs the recursive result as it is for the items that it skips, so
                        // each path has to output it, or the fold can still drop it for the others.
                        let (base, recursing, conditional) = if then_fired {
                            (else_region, then_region, then_conditional)
                        } else {
                            (then_region, else_region, else_conditional)
                        };
                        let is_listed = self.loop_bodies.last().is_some_and(|body| {
                            let reads: Vec<usize> = (body.reads..self.loop_reads.len())
                                .filter(|&index| self.loop_reads[index].symbol == body.symbol)
                                .collect();
                            (self.regions_reading(body, &reads, &[], None)).contains(&recursing)
                        });
                        if !conditional && is_listed {
                            self.regions[base].guaranteed_once = true;
                            if let Some(body) = self.loop_bodies.last_mut() {
                                body.is_map = true;
                            }
                        }
                    }
                } else {
                    self.cut_field = CutField::of_value(cut_field.as_ref());
                    self.walk_same(&read_as, *then, env, then_region, structure);
                    self.cut_field = CutField::of_value(cut_field.as_ref());
                    self.walk_same(&read_as, *else_, env, else_region, structure);
                }
            }
            // `a && b` is `if a { b } else { false }` and `a || b` is `if a { true } else { b }`,
            // with the right operand as it is, not turned into `1` or `()` again: a value that's
            // cast to `Bool` is output whole where the left operand doesn't decide. So it's
            // walked like the branch of an `if`, next to a branch that outputs nothing.
            Hir::Binary(BinaryOp::And | BinaryOp::Or, _, right) => {
                let group = self.regions.len();
                let raising = always_raises(self.db, *right, EXIT_DEPTH);
                let right_region = self.child_region(region, Some(group), false, raising);
                self.child_region(region, Some(group), false, false);
                self.walk_same(&read_as, *right, env, right_region, structure);
            }
            Hir::Block(block) => {
                let statements = block.reachable_statements();
                let mut current = region;
                for (index, statement) in statements.iter().enumerate() {
                    match statement {
                        Statement::Return(hir, _) => {
                            self.cut_field = CutField::of_value(cut_field.as_ref());
                            self.walk_same(&read_as, *hir, env, current, structure);
                        }
                        Statement::Raise(..) => {}
                        Statement::If(statement) => {
                            let raising = always_raises(self.db, statement.then, EXIT_DEPTH);
                            if index + 1 < statements.len() || block.reachable_body().is_some() {
                                // The branch and the rest of the block are the two ways through
                                // the statement, so a binding holds on every path through
                                // `current` only when it holds on both: they are sibling regions
                                // of one group and their must-sets are intersected (see
                                // `must_of`). A helper that signs on every return path — an
                                // early `return` in the branch and the signature again in the
                                // fall-through — covers uses after a direct call. A branch that
                                // always raises fails the spend, so it doesn't dilute the
                                // intersection.
                                let group = self.regions.len();
                                let then_region =
                                    self.child_region(current, Some(group), false, raising);
                                self.cut_field = CutField::of_value(cut_field.as_ref());
                                self.walk_same(
                                    &read_as,
                                    statement.then,
                                    env,
                                    then_region,
                                    structure,
                                );
                                current = self.child_region(current, Some(group), false, false);
                            } else {
                                // No continuation: the branch may not execute, so its bindings
                                // don't hold on every path through `current`.
                                let then_region = self.child_region(current, None, true, raising);
                                self.cut_field = CutField::of_value(cut_field.as_ref());
                                self.walk_same(
                                    &read_as,
                                    statement.then,
                                    env,
                                    then_region,
                                    structure,
                                );
                            }
                        }
                        Statement::Control(statement) => {
                            // The branches are walked as sibling regions by the `if` chain's own
                            // arm; the rest of the block is reached only on the paths that fall
                            // through, so it's a region of its own. When a branch may return,
                            // the rest isn't reached on every path, so the region is optional —
                            // its references don't hold on every path through the block.
                            self.cut_field = CutField::of_value(cut_field.as_ref());
                            self.walk_same(&read_as, statement.hir, env, current, structure);
                            if index + 1 < statements.len() || block.reachable_body().is_some() {
                                current =
                                    self.child_region(current, None, statement.may_return, false);
                            }
                        }
                        _ => {}
                    }
                }
                if let Some(body) = block.reachable_body() {
                    self.cut_field = CutField::of_value(cut_field.as_ref());
                    self.walk_same(&read_as, body, env, current, structure);
                }
            }
            // What's written, not what it evaluates to: the result is the same value as pairs
            // and atoms, in which a condition that's built by a struct initializer can't be told
            // from data any more. A const expression holds nothing from the solution, but a
            // signature, an assertion or a coin that's written in one is output all the same.
            // It's walked for those conditions only (see `in_const`): what it's written as isn't
            // code that runs when the coin is spent.
            //
            // One that writes no struct initializer has no condition to find, so it's walked
            // as its result, which is data: the calls that compute it aren't looked into.
            Hir::Const(expression) => match expression.result {
                Some(result) if is_evaluated(expression) => {
                    if self.writes_struct(expression.value, env) {
                        self.in_const = true;
                        self.walk_same(&read_as, expression.value, env, region, structure);
                    } else {
                        self.walk_same(&read_as, result, env, region, structure);
                    }
                }
                _ => self.walk_same(&read_as, expression.value, env, region, structure),
            },
            Hir::Unary(op, child) => {
                // A projection in output position — a loop item, a tuple field: walk the base
                // so conditions read out of a list are examined. Through a loop parameter the
                // base resolves to the argument in the caller's context, keeping the structure
                // flag, so a signature inside the list still binds. Other operations (length,
                // arithmetic) output a derived scalar, not their operand's structure, so their
                // base is walked as uses only.
                let base_structure = structure && matches!(op, UnaryOp::First | UnaryOp::Rest);
                // The base of a projection is the list or tuple being decomposed, not an item:
                // clear the item mark so a list reached here is walked as a list and its own
                // elements are marked as items (a loop item is `first` of the loop parameter).
                let saved = self.in_list_item;
                if matches!(op, UnaryOp::First | UnaryOp::Rest) {
                    self.in_list_item = false;
                    // Only loops project this way in output position: the base is their list
                    self.shape = Rc::new(Shape::List);
                }
                let projections = self.projections.len();
                if let Hir::Reference(parameter) = self.db.hir(*child) {
                    self.projections.push(*parameter);
                }
                let projects = matches!(op, UnaryOp::First | UnaryOp::Rest);
                if projects {
                    let item = self.in_list_item;
                    self.in_list_item = saved;
                    if !self.note_solution_passthrough(hir, env, region, structure, &read_as) {
                        self.note_reached(hir, env, region, structure, &read_as);
                    }
                    self.in_list_item = item;
                    self.projecting += 1;
                }
                self.walk_output(*child, env, region, base_structure);
                if projects {
                    self.projecting -= 1;
                }
                self.projections.truncate(projections);
                self.in_list_item = saved;
            }
            // A call inside of a const expression is only walked for the conditions that are
            // written in what it runs. Without one there's nothing to find, in a tree of calls
            // that can be large for the atom that it computes.
            Hir::FunctionCall(_) if self.in_const && !self.writes_struct(hir, env) => {}
            Hir::FunctionCall(call) => {
                if let Some((symbol, function, mut callee_env)) =
                    self.visible_callee(call.function, env, CALLEE_DEPTH)
                {
                    // The compiler's `spread` builtin, which a list spread before the last item
                    // is compiled to (its body is synthesized, so it has no source location and
                    // can't be named in user code): `spread(items, rest)` outputs the items'
                    // elements followed by rest, so both arguments are output structure — walk
                    // them at the call site rather than through the builtin's body, which
                    // reaches its parameters through `first`/`rest` operations.
                    let is_spread = function
                        .name
                        .as_ref()
                        .is_some_and(|name| name.text() == "spread")
                        && self.db.hir_srcloc(function.body).is_none();
                    if is_spread {
                        let positions = self.positions.len();
                        for &arg in &call.args {
                            self.read_as.clone_from(&read_as);
                            self.walk_as(Rc::new(Shape::List), arg, env, region, structure);
                            self.positions.push(Position::Elsewhere);
                        }
                        self.positions.truncate(positions);
                        return;
                    }
                    // The arguments are evaluated before the callee is marked as being walked,
                    // so a nested call to the same function in an argument isn't cut as
                    // recursive; only a call from inside the body is.
                    let frame = self.call_frame(symbol, &function, &call.args, env);
                    if self.visiting.insert(symbol) {
                        callee_env.push(frame);
                        // A loop body may not execute, so its bindings don't hold on every path
                        // through the call site. It's flagged as a loop body: its bindings
                        // re-execute for every iteration, which the unexamined-recursion check
                        // relies on.
                        let body_region = if function.kind == FunctionKind::Loop {
                            let id = self.child_region(region, None, true, false);
                            self.regions[id].loop_body = true;
                            self.regions[id].loop_symbol = Some(symbol);
                            id
                        } else {
                            let id = self.child_region(region, None, false, false);
                            self.regions[id].transparent = true;
                            id
                        };
                        // A loop is the code of the function that it's written in
                        let is_site = function.kind != FunctionKind::Loop;
                        if is_site {
                            self.sites.push(hir);
                        }
                        self.enter_loop(symbol, body_region, None);
                        self.body_stack.push((symbol, body_region));
                        let positions = self.positions.len();
                        if is_unchecked_cast(self.db, &function) {
                            self.positions.push(Position::Elsewhere);
                        }
                        // A field that's read from the call is read from what the function
                        // returns. A loop's own bookkeeping is left as it is.
                        if function.kind != FunctionKind::Loop {
                            self.cut_field = CutField::of_value(cut_field.as_ref());
                            if is_unchecked_cast(self.db, &function)
                                && let Some(field) = &mut self.cut_field
                            {
                                field.is_elsewhere = true;
                            }
                        }
                        self.walk_same(
                            &read_as,
                            function.body,
                            &callee_env,
                            body_region,
                            structure,
                        );
                        self.positions.truncate(positions);
                        self.body_stack.pop();
                        self.exit_loop(symbol);
                        if is_site {
                            self.sites.pop();
                        }
                        self.visiting.remove(&symbol);
                    } else {
                        self.casts_lost |= self.in_cast && function.kind == FunctionKind::Loop;
                        // The body that's being walked runs again for this call. If the walk
                        // doesn't know which region that is, it's any of them.
                        let mut bodies = 0;
                        for index in 0..self.body_stack.len() {
                            let (callee, root) = self.body_stack[index];
                            if callee == symbol {
                                self.regions[root].recursive = true;
                                bodies += 1;
                            }
                        }
                        if bodies == 0 {
                            self.regions[0].recursive = true;
                        }
                        // Only one field of the loop's result was walked, but the result for the
                        // rest of the list isn't read by the same field: what the body puts in
                        // the others is output by the iteration before, so all of it is walked,
                        // for uses only. There can be conditions in any of them, even if its
                        // type doesn't say so: one can be cast to a tuple, to a struct that
                        // isn't one, or to an `Int` (see `reads_of`). The same goes for a
                        // function that calls itself and reads another field of what the call
                        // returned (`Two { a: r.b, b: [coin] }`), or reads it in a way that
                        // doesn't say which field (see `CutField::of_value`).
                        if self.reads_other_field(symbol, cut_field.as_ref())
                            && self.rewalking.insert(symbol)
                        {
                            self.walk_same(&read_as, function.body, &callee_env, region, false);
                            self.rewalking.remove(&symbol);
                        }
                        self.cut_fired.insert(symbol);
                        let field = cut_field.as_ref();
                        self.read_loop(symbol, hir, region, structure, field, Forwards::Whole);
                        // Whether the recursive result reaches the output only conditionally:
                        // through a binding's value (a fold's accumulator, which the body may
                        // drop), an argument walk, or without output structure. A loop base
                        // case tagged from such a cut is not guaranteed to be in the output.
                        self.cut_conditional |= self.in_binding_value
                            || self.in_arg_walk
                            || self.in_cut_args
                            || !structure;
                        // A recursive call, cut where the function is already being walked:
                        // deeper iterations aren't examined, so fail closed and report the
                        // arguments' solution data as reaching the output unexamined.
                        // A compiler-generated loop function is named `for`, which reads as the
                        // keyword in the message, so it's described as a loop instead.
                        let callee = if function.kind == FunctionKind::Loop {
                            "a `for` loop".to_string()
                        } else {
                            function.name.as_ref().map_or_else(
                                || "(anonymous function)".to_string(),
                                |name| format!("`{}`", name.text()),
                            )
                        };
                        // Only a compiler-generated loop's own recursion is covered by
                        // induction (the body re-executes per iteration); a user function's
                        // recursion keeps the plain bound check. The cut is attributed to the
                        // callee's active body region, not the nearest enclosing loop body: a
                        // list tail after a spread loop is walked inside that loop's base case,
                        // so an outer loop's recursion can be walked inside an inner loop's
                        // regions.
                        let loop_root = if function.kind == FunctionKind::Loop {
                            self.loop_bodies
                                .iter()
                                .rev()
                                .find(|body| body.symbol == symbol && body.field.is_none())
                                .map(|body| body.region)
                        } else {
                            None
                        };
                        for (index, &arg) in call.args.iter().enumerate() {
                            let arg_value = self.value_of(arg, env, FIELDS_DEPTH);
                            for entry in &arg_value.taint {
                                self.unexamined.push(Unexamined {
                                    parameter: entry.parameter,
                                    path: entry.path.clone(),
                                    hir,
                                    loop_root,
                                    entry_root: entry.loop_root.clone(),
                                    // The recursive call of a compiler-generated loop is a
                                    // synthesized node with no source location of its own, so
                                    // the nearest user code walked is remembered as the place
                                    // to report the finding — dropping it for want of a
                                    // location would fail open.
                                    srcloc: match self.db.hir_srcloc(hir) {
                                        Some(srcloc)
                                            if matches!(
                                                srcloc.source.kind,
                                                SourceKind::File(_)
                                            ) =>
                                        {
                                            Some(srcloc.clone())
                                        }
                                        own => self.last_srcloc.clone().or_else(|| own.cloned()),
                                    },
                                    callee: callee.clone(),
                                    region,
                                });
                            }
                            // Walk the argument too, marked as from-cut: a signature among the
                            // arguments (an accumulator that carries one, say) covers the cut
                            // itself, but binds nothing else — the callee may discard its
                            // arguments, so these bindings never cover ordinary uses, and the
                            // uses found here are not reported (the cut finding covers them).
                            // The argument's parameter and the cut region are remembered so the
                            // binding can be checked against the callee's output references.
                            let saved = self.in_cut_args;
                            self.in_cut_args = true;
                            // The argument is walked in a region of its own so the forwarding
                            // check can scope the argument's own paths, and the cut is pushed
                            // so nested cuts record every enclosing level.
                            let arg_region = self.child_region(region, None, false, false);
                            self.regions[arg_region].cut_arg = true;
                            self.regions[arg_region].cut_arg_param =
                                function.fixed_parameters().get(index).copied();
                            let body_root = self
                                .body_stack
                                .iter()
                                .rev()
                                .find(|(callee, _)| *callee == symbol)
                                .map(|(_, root)| *root);
                            self.cut_stack.push(CutLevel {
                                arg_param: function.fixed_parameters().get(index).copied(),
                                region,
                                is_loop: function.kind == FunctionKind::Loop,
                                body_root,
                                arg_region,
                            });
                            // The parameter may be output elsewhere than where the call is, so
                            // outside a list the argument is classified by its own type.
                            let shape = match &*self.shape {
                                Shape::List => Rc::new(Shape::List),
                                _ if is_cons_typed(self.db, arg) => Rc::new(Shape::List),
                                _ => Rc::new(Shape::Unknown),
                            };
                            let parameter = function.fixed_parameters().get(index).copied();
                            let is_built = function.kind != FunctionKind::Loop
                                && !self.is_parameter(arg, parameter);
                            let saved_built = self.in_built_args;
                            self.in_built_args |= is_built;
                            self.walk_as(shape, arg, env, arg_region, structure);
                            self.in_built_args = saved_built;
                            self.cut_stack.pop();
                            self.in_cut_args = saved;
                        }
                    }
                } else if !self.callee_is_known_opaque(call.function, env) {
                    // The callee can't be resolved — an `if`-selected function value, a field
                    // access, a call result — so the call's output is unauditable. Fail closed:
                    // report the arguments' solution data as reaching the output unexamined,
                    // and walk the arguments for conditions they may carry. Known externals and
                    // function-typed parameters (an inner puzzle) are skipped: their results
                    // are derived values that `value_of` already reports, and conditions passed
                    // through an inner puzzle are the `passthrough_conditions` lint's scope.
                    // The callee expression itself can capture solution data — a closure over
                    // a solution value calls with no arguments at all — so its taint is
                    // reported too.
                    // What it returns can be what a body that it runs again returns, which this
                    // one may then output only a part of, as with a call of itself by name
                    for symbol in self.mark_reentered(hir, call.function, env) {
                        let field = cut_field.as_ref();
                        self.read_unfollowed(symbol, hir, env, &read_as, region, structure, field);
                    }
                    let callee_value = self.value_of(call.function, env, FIELDS_DEPTH);
                    for entry in &callee_value.taint {
                        self.unexamined.push(Unexamined {
                            parameter: entry.parameter,
                            path: entry.path.clone(),
                            hir,
                            loop_root: None,
                            entry_root: entry.loop_root.clone(),
                            srcloc: match self.db.hir_srcloc(hir) {
                                Some(srcloc)
                                    if matches!(srcloc.source.kind, SourceKind::File(_)) =>
                                {
                                    Some(srcloc.clone())
                                }
                                own => self.last_srcloc.clone().or_else(|| own.cloned()),
                            },
                            callee: "(a call this analysis cannot see into)".to_string(),
                            region,
                        });
                    }
                    for &arg in &call.args {
                        let arg_value = self.value_of(arg, env, FIELDS_DEPTH);
                        for entry in &arg_value.taint {
                            self.unexamined.push(Unexamined {
                                parameter: entry.parameter,
                                path: entry.path.clone(),
                                hir,
                                loop_root: None,
                                entry_root: entry.loop_root.clone(),
                                srcloc: match self.db.hir_srcloc(hir) {
                                    Some(srcloc)
                                        if matches!(srcloc.source.kind, SourceKind::File(_)) =>
                                    {
                                        Some(srcloc.clone())
                                    }
                                    own => self.last_srcloc.clone().or_else(|| own.cloned()),
                                },
                                callee: "(a call this analysis cannot see into)".to_string(),
                                region,
                            });
                        }
                        // The callee may output a field of a struct that it's given
                        let saved = std::mem::replace(&mut self.in_unseen_args, true);
                        self.walk_output(arg, env, region, false);
                        self.in_unseen_args = saved;
                    }
                    if self.passes_whole(structure) {
                        let taint = if callee_value.pure && !callee_value.unknown {
                            callee_value.taint.clone()
                        } else {
                            // One of several functions, or one that another call returns: any
                            // of them that's from the solution is the solution's choice
                            self.reached(call.function, env, Reading::Own)
                                .into_iter()
                                .filter_map(Reached::into_entry)
                                .collect()
                        };
                        // One of the puzzle's own functions can return the solution's conditions,
                        // which checking them doesn't change
                        let reading = self.own_reading(hir, &read_as);
                        let reached = self.reached(hir, env, reading);
                        // So can a function from the solution that one of them calls
                        let is_pure = callee_value.pure && !callee_value.unknown;
                        let returned = reached.into_iter().filter(|found| match found {
                            Reached::Solution { puzzle, .. } => !puzzle || !is_pure,
                            Reached::Call { .. } => false,
                        });
                        let is_typed = self.typed_as_conditions(hir, &read_as);
                        self.push_reached(hir, region, is_typed, returned.collect());
                        self.passed.push(Passed {
                            source: PassedSource::Call(CalleeRoot::Computed),
                            taint,
                            region,
                            hir,
                            srcloc: self.passed_srcloc(hir),
                            item: self.in_list_item,
                            enclosing: self.enclosing.clone(),
                            via: self.via.clone(),
                            typed: self.typed_as_conditions(hir, &read_as),
                            ty: self.db.hir_type(hir),
                            in_cast: self.in_cast,
                        });
                    }
                } else {
                    // A callee from outside of the puzzle can only run what it's given. If
                    // that's a function that runs a body that's being walked, such as a lambda
                    // that calls the function it's written in, the body runs again inside of
                    // the call, as often as the callee likes, and what the call returns can be
                    // what it returned (see `mark_reentered`).
                    if !call.args.is_empty() {
                        let reached = self.functions_reached(&call.args, env);
                        self.mark_reached(&reached);
                        let mut again: Vec<SymbolId> = Vec::new();
                        for body in &self.call_bodies {
                            if reached.contains(&body.symbol) && !again.contains(&body.symbol) {
                                again.push(body.symbol);
                            }
                        }
                        for symbol in again {
                            let field = cut_field.as_ref();
                            self.read_unfollowed(
                                symbol, hir, env, &read_as, region, structure, field,
                            );
                        }
                    }
                    if self.passes_whole(structure) {
                        let root = self.callee_root(call.function, env, CALLEE_DEPTH);
                        // Past the depth that it looks through, it can still be the solution's
                        let taint = if root == CalleeRoot::Computed {
                            self.reached(call.function, env, Reading::Own)
                                .into_iter()
                                .filter_map(Reached::into_entry)
                                .collect()
                        } else {
                            Taint::new()
                        };
                        self.passed.push(Passed {
                            source: PassedSource::Call(root),
                            taint,
                            region,
                            hir,
                            srcloc: self.passed_srcloc(hir),
                            item: self.in_list_item,
                            enclosing: self.enclosing.clone(),
                            via: self.via.clone(),
                            typed: self.typed_as_conditions(hir, &read_as),
                            ty: self.db.hir_type(hir),
                            in_cast: self.in_cast,
                        });
                    }
                    // r52 optional hardening
                    for &arg in &call.args {
                        let saved = std::mem::replace(&mut self.in_unseen_args, true);
                        self.walk_output(arg, env, region, false);
                        self.in_unseen_args = saved;
                    }
                }
            }
            _ => {}
        }
        if is_other_tuple {
            self.projecting -= 1;
        }
        self.field_base = field_base;
    }

    /// Whether a struct initializer is written in the node, or in anything that the walk can get
    /// to from it: the values of the bindings and constants and the bodies of the functions that
    /// it names, and what a parameter was given where the function that's being walked was
    /// called. The walk records a condition where one is written, and nowhere else, so in a
    /// constant without one it finds nothing, however large the tree of calls is that computes
    /// it. Says that there is one where it can't tell: when the steps run out, and for a
    /// parameter that has no argument here.
    fn writes_struct(&mut self, hir: HirId, env: &Env) -> bool {
        let frame = env.last().map(|frame| frame.id);
        let known = self.writes_struct.get(&(hir, None));
        if let Some(&known) = known.or_else(|| self.writes_struct.get(&(hir, frame))) {
            return known;
        }
        let db = self.db;
        let mut steps = WRITTEN_STEPS;
        let mut seen: HashSet<(HirId, Option<usize>)> = HashSet::new();
        // The parameters of the functions whose bodies are looked at: one holds what a call
        // gives it, and the call is looked at where it's written
        let mut own: HashSet<SymbolId> = HashSet::new();
        let mut given = false;
        let mut found = false;
        let mut stack: Vec<(HirId, Rc<Env>)> = vec![(hir, env.into())];
        while let Some((hir, env)) = stack.pop() {
            if !seen.insert((hir, env.last().map(|frame| frame.id))) {
                continue;
            }
            let Some(left) = steps.checked_sub(1) else {
                found = true;
                break;
            };
            steps = left;
            let node = db.hir(hir);
            match node {
                Hir::Struct(_) => {
                    found = true;
                    break;
                }
                Hir::Reference(symbol) => match db.symbol(*symbol) {
                    Symbol::Binding(binding) => stack.push((binding.value.hir, env.clone())),
                    Symbol::Constant(constant) => stack.push((constant.value.hir, env.clone())),
                    Symbol::Function(function) => {
                        own.extend(function.parameters.iter().copied());
                        stack.push((function.body, env.clone()));
                    }
                    Symbol::Parameter(_) => match lookup_arg(&env, *symbol) {
                        Some((args, held)) => {
                            given = true;
                            for arg in args {
                                stack.push((arg, held.caller.clone()));
                            }
                        }
                        None if own.contains(symbol) => {}
                        None => {
                            found = true;
                            break;
                        }
                    },
                    _ => {}
                },
                Hir::Lambda(symbol) | Hir::Program(symbol) => {
                    if let Symbol::Function(function) = db.symbol(*symbol) {
                        own.extend(function.parameters.iter().copied());
                        stack.push((function.body, env.clone()));
                    }
                }
                _ => {}
            }
            stack.extend(node.children().map(|child| (child, env.clone())));
        }
        self.writes_struct
            .insert((hir, frame.filter(|_| given)), found);
        found
    }

    /// Whether the value at this node is output whole, as conditions passed through: in output
    /// structure, not inside a `first`/`rest` projection, not inside the arguments of a cut
    /// recursive call, not inside a struct initializer that is itself in list-item position, and
    /// in a position that is a list item, holds a list, or is unknown.
    fn passes_whole(&self, structure: bool) -> bool {
        structure
            && !self.in_const
            && self.projecting == 0
            && !self.in_cut_args
            && !self.enclosing.iter().any(|&(_, in_item)| in_item)
            && (self.in_list_item || holds_conditions(&self.shape))
    }

    fn typed_as_conditions(&self, hir: HirId, read_as: &[ReadAs]) -> bool {
        self.db
            .hir_type(hir)
            .is_none_or(|ty| may_hold_conditions(self.db, ty, self.elements))
            || read_as.iter().any(|part| {
                part.from.is_empty()
                    && types_at(self.db, part.ty, &part.path, self.elements)
                        .0
                        .iter()
                        .any(|&ty| may_hold_conditions(self.db, ty, self.elements))
            })
    }

    fn passed_srcloc(&self, hir: HirId) -> Option<SrcLoc> {
        match self.db.hir_srcloc(hir) {
            Some(srcloc) if matches!(srcloc.source.kind, SourceKind::File(_)) => {
                Some(srcloc.clone())
            }
            own => self.last_srcloc.clone().or_else(|| own.cloned()),
        }
    }

    fn note_solution_passthrough(
        &mut self,
        hir: HirId,
        env: &Env,
        region: usize,
        structure: bool,
        read_as: &[ReadAs],
    ) -> bool {
        if !self.passes_whole(structure) {
            return false;
        }
        let value = self.value_of(hir, env, FIELDS_DEPTH);
        if !value.pure || value.unknown || value.taint.is_empty() {
            return false;
        }
        self.passed.push(Passed {
            source: PassedSource::Solution,
            taint: value.taint,
            region,
            hir,
            srcloc: self.passed_srcloc(hir),
            item: self.in_list_item,
            enclosing: self.enclosing.clone(),
            via: self.via.clone(),
            typed: self.typed_as_conditions(hir, read_as),
            ty: self.db.hir_type(hir),
            in_cast: self.in_cast,
        });
        true
    }

    /// Records what a projection that isn't exactly a part of one parameter passes through, such
    /// as `(if flag { a } else { b }).conditions` or an item of `[condition, ...conditions]`: the
    /// value the walk has for it is a mix of everything in what it's read from.
    fn note_reached(
        &mut self,
        hir: HirId,
        env: &Env,
        region: usize,
        structure: bool,
        read_as: &[ReadAs],
    ) {
        if self.passes_whole(structure) {
            let typed = self.typed_as_conditions(hir, read_as);
            let reading = self.own_reading(hir, read_as);
            let reached = self.reached(hir, env, reading);
            self.push_reached(hir, region, typed, reached);
        }
    }

    /// Records what's passed through a position that's a list of conditions in one reading of the
    /// return type and something else in another, such as `List<Condition> | (Int, Bytes32)`.
    fn note_mixed(&mut self, hir: HirId, env: &Env, region: usize, structure: bool) {
        if structure
            && !self.in_const
            && self.projecting == 0
            && !self.in_cut_args
            && !self.enclosing.iter().any(|&(_, in_item)| in_item)
        {
            let typed = self.typed_as_conditions(hir, &[]);
            let reading = self.own_reading(hir, &[]);
            let reached = self.reached(hir, env, reading);
            self.push_reached(hir, region, typed, reached);
        }
    }

    /// Records a list that's output as a single condition, such as a `List<Any>` that's cast to one.
    /// Nothing inside of it is output structure, but it's still a condition that the puzzle didn't
    /// build.
    fn note_list_item(&mut self, hir: HirId, env: &Env, region: usize, read_as: &[ReadAs]) {
        let is_condition = read_as.iter().any(|part| {
            part.from.is_empty()
                && types_at(self.db, part.ty, &part.path, self.elements)
                    .0
                    .iter()
                    .any(|&ty| holds_variant(self.db, ty))
        });
        if is_condition && self.passes_whole(true) {
            let reached = self.reached(hir, env, Reading::Item);
            self.push_reached(hir, region, true, reached);
        }
    }

    /// Records the conditions in a tuple, list or struct that's written where it's read as something
    /// with another layout, such as `(1, (conditions, nil))` that's cast to a struct. The parts of it
    /// aren't what the output is made of, so each part of the output that can hold conditions is
    /// followed to what's laid out there instead.
    fn note_reshaped(
        &mut self,
        hir: HirId,
        env: &Env,
        region: usize,
        structure: bool,
        read_as: &[ReadAs],
    ) {
        if !self.passes_whole(structure) {
            return;
        }
        let initializer = match self.db.hir(hir) {
            Hir::Struct(initializer) => Some(initializer),
            _ => None,
        };
        let paths = initializer.map_or_else(HashMap::new, |initializer| {
            field_paths(self.db, initializer.ty)
        });
        let tail = initializer
            .filter(|initializer| initializer.tail.is_some())
            .map(|initializer| vec![TypePath::Rest; initializer.fields.len()]);
        // One of the structs that the position is declared to hold isn't read as another
        let is_declared = |fields: &Slots| {
            initializer.is_some()
                && paths
                    .iter()
                    .all(|(name, path)| fields.contains_key(&(path.clone(), name.clone())))
        };
        let (pair, fields) = match &*self.shape {
            Shape::Struct(fields) => (None, Some(fields)),
            Shape::Pair(..) => (initializer.map(|_| &self.shape), None),
            // Which one it is depends on what it's cast to. A struct that's none of the union's own
            // can be any of them.
            Shape::Either(pair, fields) => {
                let to_struct = self.is_cast_to(hir, read_as, Some(true));
                let to_pair = initializer.is_some() && self.is_cast_to(hir, read_as, Some(false));
                let to_any = initializer.is_some()
                    && !is_declared(fields)
                    && !to_struct
                    && !to_pair
                    && self.is_cast_to(hir, read_as, None);
                (
                    (to_pair || to_any).then_some(pair),
                    (to_struct || to_any).then_some(fields),
                )
            }
            _ => (None, None),
        };
        let is_either = pair.is_some() && fields.is_some();
        let fields = fields.filter(|fields| !is_declared(fields));
        let mut slots = Vec::new();
        if let Some(fields) = fields {
            // The struct's fields in the same place are walked as what's there, but only the ones with
            // the same name if it can be a pair too
            let by_name = matches!(&*self.shape, Shape::Either(..));
            let is_walked = |slot: &[TypePath]| {
                paths.iter().any(|(name, path)| {
                    path == slot && (!by_name || fields.keys().any(|(_, field)| field == name))
                })
            };
            let others = fields
                .iter()
                .filter(|((slot, _), _)| !is_walked(slot))
                .map(|(slot, shape)| (slot.clone(), shape.clone()))
                .collect();
            condition_slots(&Rc::new(Shape::Struct(others)), &mut Vec::new(), &mut slots);
        }
        if let Some(pair) = pair {
            condition_slots(pair, &mut Vec::new(), &mut slots);
        }
        // What's in the rest of a struct that's updated is walked as a whole
        slots.retain(|(slot, _)| tail.as_ref().is_none_or(|tail| !slot.starts_with(tail)));
        let mut passed = Vec::new();
        for (slot, shape) in slots {
            // Only a slot that's declared to hold conditions makes them out of something else
            let is_named = read_as.iter().any(|part| {
                let path = [&part.path[..], &slot].concat();
                part.from.is_empty()
                    && types_at(self.db, part.ty, &path, self.elements)
                        .0
                        .iter()
                        .any(|&ty| names_conditions(self.db, ty, self.elements))
            });
            let item = matches!(*shape, Shape::Item);
            let reading = match is_named {
                true if item => Reading::Item,
                true => Reading::Cast,
                false => Reading::Own,
            };
            let mut found = Vec::new();
            let mut visited = HashSet::new();
            for (part, rest) in literal_parts(self.db, hir, &slot) {
                // An atom isn't conditions, whatever it's cast to
                let reading = part_reading(self.db, reading, part);
                let steps = layout_steps(rest);
                self.reach(part, env, &steps, reading, &mut visited, &mut found);
            }
            self.reach_functions.clear();
            let mut seen = HashSet::new();
            found.retain(|reached| seen.insert(reached.clone()));
            passed.push((item, found));
        }
        if is_either {
            // What's a part of a list in one reading can be the whole list in the other
            let all: Vec<Reached> = passed
                .iter()
                .flat_map(|(_, found)| found.iter().cloned())
                .collect();
            for (_, found) in &mut passed {
                found.retain(|reached| !all.iter().any(|other| other.has_part(reached)));
            }
        }
        for (item, found) in passed {
            let saved = std::mem::replace(&mut self.in_list_item, item);
            self.push_reached(hir, region, true, found);
            self.in_list_item = saved;
        }
    }

    /// Whether a value that's written where there can be a list of conditions is, or is cast to, a
    /// tuple that has one where the list would have an item.
    fn is_other_tuple(&self, hir: HirId, read_as: &[ReadAs]) -> bool {
        let node = self.db.hir(hir);
        let is_list = match (&*self.shape, node) {
            (Shape::List | Shape::Mixed, Hir::Pair(..) | Hir::List(_) | Hir::Struct(_)) => true,
            (Shape::Either(pair, _), Hir::Pair(..) | Hir::List(_)) => {
                matches!(**pair, Shape::List | Shape::Mixed)
            }
            _ => false,
        };
        if !is_list {
            return false;
        }
        // A list of lists isn't a tuple, unless it's cast to one
        let own = value_type(self.db, hir).filter(|_| {
            !matches!(node, Hir::List(list) if list.items.iter().all(|&item| {
                value_type(self.db, item).is_none_or(|ty| names_list(self.db, ty))
            }))
        });
        let is_tuple = |ty| is_tuple_of_lists(self.db, resolved_type(self.db, ty), true);
        own.is_some_and(is_tuple)
            || read_as.iter().any(|part| {
                let is_own = self
                    .db
                    .hir_type(hir)
                    .is_some_and(|ty| part.path.is_empty() && same_type(self.db, part.ty, ty));
                // What's in the same place in the other types of a union doesn't tell
                let types = types_at(self.db, part.ty, &part.path, self.elements).0;
                part.from.is_empty()
                    && !is_own
                    && !types.is_empty()
                    && types.into_iter().all(is_tuple)
            })
    }

    /// Whether a value is read as another type than its own that holds conditions: a struct, a tuple or
    /// a list, or a union of both. That doesn't tell which one it is, and a tuple or a list can be
    /// either without a cast.
    fn is_cast_to(&self, hir: HirId, read_as: &[ReadAs], as_struct: Option<bool>) -> bool {
        read_as.iter().any(|part| {
            if !part.from.is_empty() {
                return false;
            }
            let mut members = Vec::new();
            for ty in types_at(self.db, part.ty, &part.path, self.elements).0 {
                shape_members(self.db, ty, FIELDS_DEPTH, &mut members);
            }
            members.retain(|&ty| names_conditions(self.db, ty, self.elements));
            !members.is_empty()
                && members.iter().all(|&ty| {
                    // The value's own struct isn't a cast, even where its type was allocated again
                    // with a part that isn't substituted, such as what a helper returns it as
                    as_struct.is_none_or(|as_struct| is_struct(self.db, ty) == as_struct)
                        && self.db.hir_type(hir).is_none_or(|own| {
                            !same_type(self.db, own, ty) && !is_same_struct(self.db, own, ty)
                        })
                })
        })
    }

    /// How a value in output position is read: if its own type holds no conditions, or doesn't say
    /// that it does, it's only output as them because of a cast around it. What's in it can have a
    /// type that holds none either, such as a `List<Payment>` in an `Any` field.
    fn own_reading(&self, hir: HirId, read_as: &[ReadAs]) -> Reading {
        let Some(ty) = self.db.hir_type(hir) else {
            return Reading::Own;
        };
        let is_cast = !names_conditions(self.db, ty, self.elements)
            && read_as.iter().any(|part| {
                part.from.is_empty()
                    && types_at(self.db, part.ty, &part.path, self.elements)
                        .0
                        .iter()
                        .any(|&ty| names_conditions(self.db, ty, self.elements))
            });
        if is_cast || !may_hold_conditions(self.db, ty, self.elements) {
            Reading::Cast
        } else {
            Reading::Own
        }
    }

    fn push_reached(&mut self, hir: HirId, region: usize, typed: bool, reached: Vec<Reached>) {
        for reached in reached {
            let hidden = reached.hidden();
            let (source, via) = match &reached {
                Reached::Solution { puzzle: false, .. } => (PassedSource::Solution, Vec::new()),
                Reached::Solution { puzzle: true, .. } => {
                    (PassedSource::Call(CalleeRoot::Computed), Vec::new())
                }
                Reached::Call { root, via, .. } => {
                    let mut all = self.via.clone();
                    all.extend(via);
                    (PassedSource::Call(root.clone()), all)
                }
            };
            self.passed.push(Passed {
                source,
                taint: reached.into_entry().into_iter().collect(),
                region,
                hir,
                srcloc: self.passed_srcloc(hir),
                item: self.in_list_item,
                enclosing: self.enclosing.clone(),
                via,
                typed: typed && hidden.is_none(),
                ty: hidden.or_else(|| self.db.hir_type(hir)),
                in_cast: self.in_cast,
            });
        }
    }

    /// The solution data that a value is, or holds as conditions, on any path through it, and the
    /// calls that can't be seen into whose results it is.
    fn reached(&mut self, hir: HirId, env: &Env, reading: Reading) -> Vec<Reached> {
        let mut found = Vec::new();
        self.reach(hir, env, &[], reading, &mut HashSet::new(), &mut found);
        self.reach_functions.clear();
        let mut seen = HashSet::new();
        found.retain(|reached| seen.insert(reached.clone()));
        found
    }

    /// Follows the part of a value that the steps read, the last one first, to where it comes
    /// from: through bindings, branches, blocks, constructors, casts and the bodies of the
    /// functions that are called.
    fn reach(
        &mut self,
        hir: HirId,
        env: &Env,
        steps: &[Step],
        reading: Reading,
        visited: &mut ReachVisited,
        found: &mut Vec<Reached>,
    ) {
        let outer_hidden = self.reach_hidden;
        // Data that's next to the conditions in what's output, such as a puzzle's state, unless a cast
        // makes it conditions, such as the `List<Payment>` of a struct that's cast to another one
        if steps.is_empty()
            && reading == Reading::Own
            && let Some(ty) = value_type(self.db, hir)
        {
            let is_data = !may_hold_conditions(self.db, ty, self.elements);
            if is_data && !hides_condition(self.db, ty, self.elements) {
                return;
            }
            if is_data
                || outer_hidden.is_some()
                    && !matches!(
                        self.db.ty(resolved_type(self.db, ty)),
                        Type::Any | Type::Generic(_)
                    )
            {
                self.reach_hidden = Some(ty);
            }
        }
        let frame = env.last().map_or(0, |frame| frame.id);
        if !visited.insert((hir, frame, steps.to_vec(), reading, self.reach_hidden)) {
            self.reach_hidden = outer_hidden;
            return;
        }
        // The projections are kept for each node, so a long chain of them is work too, and so are long
        // names
        let length: usize = steps.iter().map(|step| 1 + step.name.len() / 64).sum();
        self.reach_steps += 1 + length / FIELDS_DEPTH;
        if self.reach_steps > STEP_BUDGET {
            self.budget_exceeded = true;
        } else {
            rue_types::grow_stack(|| self.reach_inner(hir, env, steps, reading, visited, found));
        }
        self.reach_hidden = outer_hidden;
    }

    fn reach_inner(
        &mut self,
        hir: HirId,
        env: &Env,
        steps: &[Step],
        reading: Reading,
        visited: &mut ReachVisited,
        found: &mut Vec<Reached>,
    ) {
        let db = self.db;
        match db.hir(hir) {
            Hir::Reference(symbol) => match db.symbol(*symbol) {
                Symbol::Binding(binding) => {
                    self.whole_refs.entry(*symbol).or_default().insert(hir);
                    self.reach_via.push(*symbol);
                    self.reach(binding.value.hir, env, steps, reading, visited, found);
                    self.reach_via.pop();
                }
                Symbol::Function(function)
                    if function.kind != FunctionKind::External && steps.is_empty() =>
                {
                    self.reach_functions.push((*symbol, env.to_vec()));
                }
                Symbol::Function(_) => self.reach_trusted = true,
                Symbol::Constant(constant) => {
                    self.reach(constant.value.hir, env, steps, reading, visited, found);
                }
                Symbol::Parameter(_) => {
                    if let Some((args, frame)) = lookup_arg(env, *symbol) {
                        let mut steps = steps.to_vec();
                        if frame.is_loop {
                            // The list's own projections, which come first
                            for step in steps.iter_mut().rev() {
                                if step.name != "first" && step.name != "rest" {
                                    break;
                                }
                                step.exact = false;
                            }
                        }
                        // Several arguments are what's in a spread parameter, in order
                        let is_whole = args.len() == 1;
                        let visiting =
                            std::mem::replace(&mut self.visiting, frame.visiting.clone());
                        self.whole_refs.entry(*symbol).or_default().insert(hir);
                        self.reach_via.push(*symbol);
                        for arg in args {
                            let steps = if is_whole { &steps[..] } else { &[] };
                            self.reach(arg, &frame.caller, steps, reading, visited, found);
                        }
                        self.reach_via.pop();
                        self.visiting = visiting;
                    } else if self.sources.contains(symbol) {
                        let path: Vec<&Step> =
                            steps.iter().rev().take_while(|step| step.exact).collect();
                        // The rest of a struct that's updated has the same fields as the struct
                        let path = path
                            .iter()
                            .enumerate()
                            .filter(|(index, step)| {
                                !is_rest_step(&step.name) || index + 1 == path.len()
                            })
                            .map(|(_, step)| step.name.clone())
                            .collect();
                        found.push(Reached::Solution {
                            parameter: *symbol,
                            path,
                            puzzle: false,
                            hidden: self.reach_hidden,
                        });
                    } else {
                        self.reach_trusted = true;
                    }
                }
                _ => {}
            },
            Hir::Lambda(symbol) if steps.is_empty() => {
                self.reach_functions.push((*symbol, env.to_vec()));
            }
            Hir::Cast(inner) => self.reach_cast(hir, *inner, env, steps, reading, visited, found),
            Hir::Const(expression) => {
                let value = expression.result.unwrap_or(expression.value);
                self.reach(value, env, steps, reading, visited, found);
            }
            Hir::FieldAccess(access) => {
                if let FieldKind::Path(_) = &access.kind {
                    let steps = with_step(steps, &access.name);
                    self.reach(access.value, env, &steps, reading, visited, found);
                }
            }
            Hir::Unary(op @ (UnaryOp::First | UnaryOp::Rest), child) => {
                let name = if matches!(op, UnaryOp::First) {
                    "first"
                } else {
                    "rest"
                };
                let steps = with_step(steps, name);
                self.reach(*child, env, &steps, reading, visited, found);
            }
            Hir::If(_, then, else_, _) => {
                for branch in [*then, *else_] {
                    if !always_raises(db, branch, EXIT_DEPTH) {
                        self.reach(branch, env, steps, reading, visited, found);
                    }
                }
            }
            // The right operand of `&&` and `||` is the value as it is where the left one
            // doesn't decide (see the output walk)
            Hir::Binary(BinaryOp::And | BinaryOp::Or, _, right) => {
                if !always_raises(db, *right, EXIT_DEPTH) {
                    self.reach(*right, env, steps, reading, visited, found);
                }
            }
            Hir::Block(block) => {
                for statement in block.reachable_statements() {
                    let exit = match statement {
                        Statement::Return(hir, _) => *hir,
                        Statement::If(statement) => statement.then,
                        Statement::Control(statement) => statement.hir,
                        _ => continue,
                    };
                    // What a branch evaluates to is only output if it's returned
                    if matches!(statement, Statement::Return(..)) || control_may_return(db, exit) {
                        self.reach(exit, env, steps, reading, visited, found);
                    }
                }
                if let Some(body) = block.reachable_body() {
                    self.reach(body, env, steps, reading, visited, found);
                }
            }
            Hir::Struct(initializer) => {
                let mut steps = steps;
                while let Some((step, rest)) = steps.split_last()
                    && is_rest_step(&step.name)
                    && !rest.is_empty()
                {
                    steps = rest;
                }
                if let Some((step, rest)) = steps.split_last()
                    && !is_rest_step(&step.name)
                {
                    let field = initializer
                        .fields
                        .iter()
                        .find(|field| field.name == step.name);
                    if let Some(field) = field {
                        self.reach(field.value, env, rest, reading, visited, found);
                        return;
                    }
                    if let Some(tail) = &initializer.tail {
                        self.reach(tail.value, env, steps, reading, visited, found);
                        return;
                    }
                }
                if reading == Reading::Item {
                    return;
                }
                // The fields of a condition are data
                let ty = resolved_type(db, initializer.ty);
                if let Type::Struct(struct_) = db.ty(ty)
                    && is_variant(db, struct_, self.elements)
                    && reading != Reading::Inside
                {
                    return;
                }
                for field in &initializer.fields {
                    let field_reading = match reading {
                        Reading::Inside => part_reading(db, reading, field.value),
                        // The struct can be the condition, so a field that's plainly data, such as
                        // its memos, isn't one
                        Reading::Cast
                            if value_type(db, field.value)
                                .is_none_or(|ty| hides_condition(db, ty, self.elements)) =>
                        {
                            Reading::Cast
                        }
                        _ => Reading::Own,
                    };
                    self.reach(field.value, env, &[], field_reading, visited, found);
                }
                if let Some(tail) = &initializer.tail {
                    self.reach(tail.value, env, &[], reading, visited, found);
                }
            }
            Hir::Pair(first, rest) => match steps.split_last() {
                // Another iteration of a loop reads the rest of the list too
                Some((step, _)) if !step.exact => {
                    self.reach_items(&[*first], Some(*rest), env, steps, reading, visited, found);
                }
                Some((step, after)) if step.name == "first" => {
                    self.reach(*first, env, after, reading, visited, found);
                }
                Some((step, after)) if step.name == "rest" => {
                    self.reach(*rest, env, after, reading, visited, found);
                }
                _ if reading == Reading::Item => {}
                _ => {
                    for part in [*first, *rest] {
                        let reading = part_reading(db, reading, part);
                        self.reach(part, env, &[], reading, visited, found);
                    }
                }
            },
            Hir::List(list) => {
                let (tail, items) = match list.items.split_last() {
                    Some((tail, items)) if !list.nil_terminated => (Some(*tail), items),
                    _ => (None, &list.items[..]),
                };
                self.reach_items(items, tail, env, steps, reading, visited, found);
            }
            Hir::FunctionCall(call) => {
                let Some((symbol, function, callee_env)) =
                    self.visible_callee(call.function, env, CALLEE_DEPTH)
                else {
                    self.reach_computed(call, env, steps, reading, visited, found);
                    return;
                };
                if is_unchecked_cast(db, &function) {
                    for &arg in &call.args {
                        self.reach_cast(hir, arg, env, steps, reading, visited, found);
                    }
                    return;
                }
                let is_spread = function
                    .name
                    .as_ref()
                    .is_some_and(|name| name.text() == "spread")
                    && db.hir_srcloc(function.body).is_none();
                if is_spread {
                    // Where the first list ends isn't known, so neither is which item is read
                    let mut any = steps.to_vec();
                    for step in any.iter_mut().rev() {
                        step.exact = false;
                        if step.name != "rest" {
                            break;
                        }
                    }
                    for &arg in &call.args {
                        self.reach(arg, env, &any, reading, visited, found);
                    }
                    return;
                }
                // The result of a recursive call is what its other paths return, which are
                // followed already, given its arguments, which `malleable_condition` reports
                let frame =
                    self.value_frame(hir, (symbol, &function, &callee_env), &call.args, env);
                let callee = (symbol, callee_env);
                self.reach_body(callee, frame, steps, reading, visited, found);
            }
            _ => {}
        }
    }

    /// Follows what a call returns through the body of the function that's called.
    #[allow(clippy::too_many_arguments)]
    fn reach_body(
        &mut self,
        (symbol, mut callee_env): (SymbolId, Vec<Rc<Frame>>),
        frame: Rc<Frame>,
        steps: &[Step],
        reading: Reading,
        visited: &mut ReachVisited,
        found: &mut Vec<Reached>,
    ) {
        let Symbol::Function(function) = self.db.symbol(symbol) else {
            return;
        };
        let body = function.body;
        if self.visiting.insert(symbol) {
            callee_env.push(frame);
            self.reach(body, &callee_env, steps, reading, visited, found);
            self.visiting.remove(&symbol);
        }
    }

    /// Follows what a call returns if the callee isn't one function that can be seen into: it may be
    /// one of several of the puzzle's own, which are followed, or one from somewhere else.
    #[allow(clippy::too_many_arguments)]
    fn reach_computed(
        &mut self,
        call: &crate::FunctionCall,
        env: &Env,
        steps: &[Step],
        reading: Reading,
        visited: &mut ReachVisited,
        found: &mut Vec<Reached>,
    ) {
        let functions = std::mem::take(&mut self.reach_functions);
        let trusted = std::mem::take(&mut self.reach_trusted);
        let hidden = self.reach_hidden.take();
        let mut callees = Vec::new();
        // Not the nodes that were already followed, since the functions found there are needed here
        let callee_visited = &mut HashSet::new();
        self.reach(
            call.function,
            env,
            &[],
            Reading::Own,
            callee_visited,
            &mut callees,
        );
        let functions = std::mem::replace(&mut self.reach_functions, functions);
        let is_own = !functions.is_empty() && !self.reach_trusted;
        self.reach_trusted = trusted;
        self.reach_hidden = hidden;
        for callee in functions {
            let Symbol::Function(function) = self.db.symbol(callee.0) else {
                continue;
            };
            // Not `value_frame`, which has one frame for each call, whichever function it calls
            let frame = self.call_frame(callee.0, function, &call.args, env);
            self.reach_body(callee, frame, steps, reading, visited, found);
        }
        // A result that's taken apart isn't passed through whole
        if !steps.is_empty() {
            return;
        }
        let from_solution = callees
            .iter()
            .any(|callee| matches!(callee, Reached::Solution { .. }));
        for callee in callees {
            if let Reached::Solution {
                parameter, path, ..
            } = callee
            {
                found.push(Reached::Solution {
                    parameter,
                    path,
                    puzzle: true,
                    hidden: self.reach_hidden,
                });
            }
        }
        if !from_solution && !is_own {
            found.push(Reached::Call {
                root: self.callee_root(call.function, env, CALLEE_DEPTH),
                via: self.reach_via.clone(),
                hidden: self.reach_hidden,
            });
        }
    }

    /// Follows the value inside of a cast. If it's laid out differently, the steps are the names of
    /// other parts of it, so the whole value is followed instead.
    #[allow(clippy::too_many_arguments)]
    fn reach_cast(
        &mut self,
        outer: HirId,
        inner: HirId,
        env: &Env,
        steps: &[Step],
        reading: Reading,
        visited: &mut ReachVisited,
        found: &mut Vec<Reached>,
    ) {
        if cast_reinterprets(self.db, outer, inner) {
            let reading = match reading {
                _ if !steps.is_empty() => Reading::Inside,
                Reading::Own => Reading::Cast,
                reading => reading,
            };
            self.reach(inner, env, &[], reading, visited, found);
        } else {
            self.reach(inner, env, steps, reading, visited, found);
        }
    }

    /// Follows the part of a list that the steps read: its items, and the list that comes after
    /// them if it isn't nil.
    #[allow(clippy::too_many_arguments)]
    fn reach_items(
        &mut self,
        mut items: &[HirId],
        tail: Option<HirId>,
        env: &Env,
        mut steps: &[Step],
        reading: Reading,
        visited: &mut ReachVisited,
        found: &mut Vec<Reached>,
    ) {
        while let Some((step, after)) = steps.split_last() {
            if step.name == "rest" && !step.exact {
                steps = after;
            } else if step.name == "rest"
                && let [_, others @ ..] = items
            {
                items = others;
                steps = after;
            } else {
                break;
            }
        }
        match steps.split_last() {
            Some((step, after)) if step.name == "first" => {
                let read = if step.exact {
                    &items[..items.len().min(1)]
                } else {
                    items
                };
                for &item in read {
                    self.reach(item, env, after, reading, visited, found);
                }
                if let Some(tail) = tail
                    && (!step.exact || read.is_empty())
                {
                    self.reach(tail, env, steps, reading, visited, found);
                }
            }
            Some(_) => {
                if let Some(tail) = tail {
                    self.reach(tail, env, steps, reading, visited, found);
                }
            }
            // `[...list]` is the list
            None if reading == Reading::Item => {
                if let (Some(tail), []) = (tail, items) {
                    self.reach(tail, env, &[], reading, visited, found);
                }
            }
            None => {
                for &item in items.iter().chain(&tail) {
                    let reading = part_reading(self.db, reading, item);
                    self.reach(item, env, &[], reading, visited, found);
                }
            }
        }
    }

    fn callee_root(&self, hir: HirId, env: &Env, depth: usize) -> CalleeRoot {
        if depth == 0 {
            return CalleeRoot::Computed;
        }
        match self.db.hir(hir) {
            Hir::Reference(symbol) => match self.db.symbol(*symbol) {
                Symbol::Function(function) if function.kind == FunctionKind::External => {
                    CalleeRoot::External(*symbol)
                }
                Symbol::Parameter(_) => match lookup_arg(env, *symbol) {
                    None => CalleeRoot::Parameter(*symbol),
                    Some((args, frame)) if args.len() == 1 => {
                        self.callee_root(args[0], &frame.caller, depth - 1)
                    }
                    Some(_) => CalleeRoot::Computed,
                },
                Symbol::Binding(binding) => self.callee_root(binding.value.hir, env, depth - 1),
                Symbol::Constant(constant) => self.callee_root(constant.value.hir, env, depth - 1),
                _ => CalleeRoot::Computed,
            },
            Hir::Cast(inner) => self.callee_root(*inner, env, depth - 1),
            _ => CalleeRoot::Computed,
        }
    }

    /// The nearest user code walked, for a struct whose own location can't be reported at: one in
    /// standard-library code would put the warning where the user can't see it or silence it, and
    /// a struct that's updated from a value that isn't a path (`Pay { ...mk(), amount: x }`) has
    /// none, since it's inside of a block that binds the value.
    fn fallback_srcloc(&self, hir: HirId) -> Option<SrcLoc> {
        match self.db.hir_srcloc(hir) {
            Some(srcloc) if matches!(srcloc.source.kind, SourceKind::File(_)) => None,
            _ => self.last_srcloc.clone(),
        }
    }

    /// Remembers that the function's body is being walked: a loop's, or another function's,
    /// which may call itself.
    fn enter_loop(&mut self, symbol: SymbolId, region: usize, field: Option<Position>) {
        let Symbol::Function(function) = self.db.symbol(symbol) else {
            return;
        };
        let body = LoopBody {
            symbol,
            region,
            field,
            candidates: self.candidates.len(),
            asserted: self.asserted.len(),
            reads: self.loop_reads.len(),
            projections: self.projections.len(),
            positions: self.positions.len(),
            sites: self.sites.len(),
            in_list_item: self.in_list_item,
            is_map: false,
        };
        if function.kind == FunctionKind::Loop {
            self.loop_bodies.push(body);
        } else {
            self.call_bodies.push(body);
        }
    }

    /// Remembers that a loop's body reads the result of the iteration before, and which part of
    /// the iteration's own result that is. `call` is the call whose result it is, and `forwards`
    /// how much of that result the call returns: a call that isn't followed can return a part of
    /// it only (see `read_unfollowed`), which is then no part of the iteration's own result
    /// that's known, wherever it's output. Or it returns a list that the result is spread into,
    /// which is all of it, somewhere later in the list: no field of it is known then.
    fn read_loop(
        &mut self,
        symbol: SymbolId,
        call: HirId,
        region: usize,
        structure: bool,
        cut_field: Option<&CutField>,
        forwards: Forwards,
    ) {
        // PROTOTYPE: a body that's walked once more for its uses stands for another run of that
        // function: what it calls there is a part of that run's result, which is read already
        if self
            .call_bodies
            .iter()
            .any(|body| self.rewalking.contains(&body.symbol))
            && !self.rewalking.contains(&symbol)
        {
            return;
        }
        let bodies = self.loop_bodies.iter().chain(&self.call_bodies);
        let Some(body) = bodies.rev().find(|body| body.symbol == symbol) else {
            return;
        };
        let sites = self.sites.get(body.sites..).unwrap_or_default().to_vec();
        let site = sites.first().copied().unwrap_or(call);
        let names = match cut_field {
            Some(field) => field.whole.as_deref(),
            None => (structure && (!self.in_list_item || body.in_list_item)).then_some(&[][..]),
        };
        // What a recursive call of a function is given is the callee's to output or to drop, in
        // a run of its body that isn't walked: an accumulator whose next value is `[...go(first),
        // ...rest_of(acc)]` keeps what `go` returned in this call and drops a part of it in the
        // next one. A fold's body is what its loop is given, and is walked for every iteration,
        // and a parameter that's passed on as it is holds the same value in the next run.
        let is_given = self.in_built_args;
        let is_whole = match forwards {
            Forwards::Part => false,
            Forwards::Moved => cut_field.is_none(),
            Forwards::Whole | Forwards::Nothing => true,
        };
        let path = names
            .filter(|_| is_whole && !is_given && self.projections.len() <= body.projections)
            .and_then(|names| {
                let positions = body.path(&self.positions);
                let mut rest = positions.iter().peekable();
                let mut path = Vec::new();
                for name in names.iter().rev() {
                    let position = rest.next()?;
                    let is_same = match position {
                        Position::Tail(_) => name.starts_with('{'),
                        _ => position.name() == name,
                    };
                    if !is_same {
                        return None;
                    }
                    path.push(position.clone());
                }
                // It can be added to, as the rest of a list
                let is_moved = rest.peek().is_some();
                rest.all(|position| !matches!(position, Position::Field(_)))
                    .then_some((path, is_moved))
            });
        let is_moved =
            (path.as_ref()).is_some_and(|&(_, is_moved)| is_moved || forwards == Forwards::Moved);
        self.loop_reads.push(LoopRead {
            symbol,
            region,
            path: path.map(|(path, _)| path),
            is_moved,
            positions: self.positions.clone(),
            call: (call, sites),
            site: Some(site),
            is_other: false,
        });
    }

    /// Whether a read of what a call of the function returned, by the field given, is of another
    /// field than the one that the function's body is being walked for (see `loop_fields`), or
    /// doesn't say which field it's of.
    fn reads_other_field(&self, symbol: SymbolId, cut_field: Option<&CutField>) -> bool {
        let walked = self.loop_fields.iter().rev();
        let mut walked = walked.filter(|(callee, ..)| *callee == symbol);
        walked.next().is_some_and(|(_, walked, _)| {
            cut_field.is_none_or(|field| field.is_elsewhere || field.name != *walked)
        })
    }

    /// Remembers that a call that the output walk doesn't follow can return what a run of the
    /// function returned, whose body is being walked (see `mark_reentered`): it's a read of the
    /// body's own result, as a call of the function by its name is. The callee may be another
    /// function than that one, though, which runs it and returns anything that it makes of the
    /// result, such as a list without its first condition. Unless every function that the callee
    /// can be, or that it's given, returns the result as it is (see `forwards`), the read is of
    /// no part that's known, and of no field that's known: the function's whole body is then
    /// walked for what it uses if only one field of its result is, as for a call by name that
    /// reads another field (see `rewalking`).
    #[allow(clippy::too_many_arguments)]
    fn read_unfollowed(
        &mut self,
        symbol: SymbolId,
        hir: HirId,
        env: &Env,
        read_as: &[ReadAs],
        region: usize,
        structure: bool,
        cut_field: Option<&CutField>,
    ) {
        let forwards = self.call_forwards(hir, env, symbol);
        let is_as_it_is = matches!(forwards, Forwards::Whole | Forwards::Nothing);
        let field = cut_field.filter(|_| is_as_it_is);
        let mut walked = self.loop_fields.iter().rev();
        let walked = walked.find(|(callee, ..)| *callee == symbol);
        if forwards != Forwards::Nothing
            && self.reads_other_field(symbol, field)
            && let Some((.., body_env)) = walked.cloned()
            && let Symbol::Function(function) = self.db.symbol(symbol)
            && self.rewalking.insert(symbol)
        {
            self.walk_same(read_as, function.body, &body_env, region, false);
            self.rewalking.remove(&symbol);
        }
        self.read_loop(symbol, hir, region, structure, cut_field, forwards);
    }

    /// How much of what a run of the function returned a call that isn't followed returns: what
    /// each function returns that the callee can be, or that the call is given, which a callee
    /// from outside of the puzzle can run and whose result it's trusted to return as it is. The
    /// function itself returns all of it. If a function among them can't be found, it isn't
    /// known.
    ///
    /// A function that the callee can be is called with the call's arguments, which are walked
    /// where the call is, so its own parameters hold nothing that isn't seen there. A function
    /// that the call is given, or that a call in the callee is given, is called by something
    /// else, with anything: what another function that it's given returned, for one. So a
    /// parameter of such a function whose type can hold conditions may hold the result, and
    /// `fn(r) => r.rest` returns a part of it. Each function is judged by itself, so that what's
    /// known of a parameter for one isn't taken to hold for another.
    fn call_forwards(&self, hir: HirId, env: &Env, symbol: SymbolId) -> Forwards {
        let Hir::FunctionCall(call) = self.db.hir(hir) else {
            return Forwards::Part;
        };
        let (callees, is_complete) = self.functions_given(&[call.function], env);
        let (given, is_known) = self.functions_given(&call.args, env);
        let mut forwards = if is_complete && is_known {
            Forwards::Nothing
        } else {
            Forwards::Part
        };
        let callees = (callees.into_iter()).map(|(function, _, is_given)| (function, !is_given));
        let given = given.into_iter().map(|(function, ..)| (function, false));
        let mut judged: Vec<(SymbolId, bool)> = Vec::new();
        for (function, is_callee) in callees.chain(given) {
            let (Hir::Reference(found) | Hir::Lambda(found)) = self.db.hir(function) else {
                continue;
            };
            if judged.contains(&(*found, is_callee)) || judged.contains(&(*found, false)) {
                continue;
            }
            judged.push((*found, is_callee));
            let returned = match self.db.symbol(*found) {
                _ if *found == symbol => Forwards::Whole,
                Symbol::Function(function) => {
                    let apart: &[SymbolId] = if is_callee { &function.parameters } else { &[] };
                    let mut active = vec![*found];
                    let mut steps = COLLECT_NODE_CAP;
                    self.forwards(function.body, symbol, apart, &mut active, &mut steps)
                }
                _ => Forwards::Part,
            };
            forwards = forwards.join(returned);
        }
        forwards
    }

    /// How much of what a run of the function returned the value of a node is, on every path:
    /// the result of a call of the function by its name is all of it, and so is what a function
    /// returns that returns that in turn, or a binding, a block or an `if` that's one of those.
    /// A value that no call of the function is evaluated for is nothing of it (see `is_apart`).
    /// Anything else may be a part of it. `apart` are the parameters that are known to hold
    /// nothing of it where the node is, and `active` the functions whose bodies it's inside of,
    /// which add nothing to what they return when they're called again.
    fn forwards(
        &self,
        hir: HirId,
        symbol: SymbolId,
        apart: &[SymbolId],
        active: &mut Vec<SymbolId>,
        steps: &mut usize,
    ) -> Forwards {
        let Some(left) = steps.checked_sub(1) else {
            return Forwards::Part;
        };
        *steps = left;
        match self.db.hir(hir) {
            Hir::Block(block) => {
                let mut exits = Vec::new();
                returned_values(self.db, hir, &mut exits);
                exits.extend(block.reachable_body());
                exits.into_iter().fold(Forwards::Nothing, |forwards, exit| {
                    forwards.join(self.forwards(exit, symbol, apart, active, steps))
                })
            }
            Hir::If(_, then, else_, _) => (self.forwards(*then, symbol, apart, active, steps))
                .join(self.forwards(*else_, symbol, apart, active, steps)),
            Hir::Reference(reference) => match self.db.symbol(*reference) {
                Symbol::Binding(binding) => {
                    self.forwards(binding.value.hir, symbol, apart, active, steps)
                }
                Symbol::Constant(constant) => {
                    self.forwards(constant.value.hir, symbol, apart, active, steps)
                }
                _ if self.is_apart(hir, symbol, apart, active, &mut Vec::new(), steps) => {
                    Forwards::Nothing
                }
                _ => Forwards::Part,
            },
            Hir::Const(expression) => {
                let value = expression.result.unwrap_or(expression.value);
                self.forwards(value, symbol, apart, active, steps)
            }
            Hir::Cast(inner) if !cast_reinterprets(self.db, hir, *inner) => {
                self.forwards(*inner, symbol, apart, active, steps)
            }
            // A list of things that are apart, with a value spread at the end that's all of the
            // result: every item of it is in the list, after the other ones. A call of a
            // function that's being judged counts as nothing where it's returned as it is,
            // since it adds nothing to what the function returns. In a list it does: whatever
            // the function returns, here it's after something else.
            Hir::List(list) => {
                let (tail, items) = match list.items.split_last() {
                    Some((tail, items)) if !list.nil_terminated => (Some(*tail), items),
                    _ => (None, &list.items[..]),
                };
                for &item in items {
                    if !self.is_apart(item, symbol, apart, active, &mut Vec::new(), steps) {
                        return Forwards::Part;
                    }
                }
                let Some(tail) = tail else {
                    return Forwards::Nothing;
                };
                match self.forwards(tail, symbol, apart, active, steps) {
                    Forwards::Part => Forwards::Part,
                    forwards if items.is_empty() => forwards,
                    Forwards::Nothing
                        if self.is_apart(tail, symbol, apart, active, &mut Vec::new(), steps) =>
                    {
                        Forwards::Nothing
                    }
                    _ => Forwards::Moved,
                }
            }
            Hir::FunctionCall(call) => {
                let Some((callee, function)) = self.named_callee(call.function) else {
                    return Forwards::Part;
                };
                // The compiler's `spread` builtin, which a spread before the last item of a
                // list is compiled to: its first argument's items, and then its second one
                let is_spread = (function.name.as_ref())
                    .is_some_and(|name| name.text() == "spread")
                    && self.db.hir_srcloc(function.body).is_none();
                if is_spread {
                    let mut is_nothing = true;
                    for &arg in &call.args {
                        match self.forwards(arg, symbol, apart, active, steps) {
                            Forwards::Part => return Forwards::Part,
                            Forwards::Nothing => {
                                is_nothing &= self.is_apart(
                                    arg,
                                    symbol,
                                    apart,
                                    active,
                                    &mut Vec::new(),
                                    steps,
                                );
                            }
                            Forwards::Whole | Forwards::Moved => is_nothing = false,
                        }
                    }
                    return if is_nothing {
                        Forwards::Nothing
                    } else {
                        Forwards::Moved
                    };
                }
                // What it's given is evaluated before it runs, and it may return a part of that
                let mut args = call.args.iter();
                if !args
                    .all(|&arg| self.is_apart(arg, symbol, apart, active, &mut Vec::new(), steps))
                {
                    Forwards::Part
                } else if callee == symbol {
                    Forwards::Whole
                } else if function.kind == FunctionKind::External {
                    // A function from outside of the puzzle that's given nothing of it. One
                    // that's given a function is found by `is_apart`.
                    Forwards::Nothing
                } else if active.contains(&callee) {
                    Forwards::Nothing
                } else {
                    // Its parameters hold what it's given here, for as long as its body is
                    // looked at
                    let mut inside = apart.to_vec();
                    inside.extend(&function.parameters);
                    active.push(callee);
                    let forwards = self.forwards(function.body, symbol, &inside, active, steps);
                    active.pop();
                    forwards
                }
            }
            _ if self.is_apart(hir, symbol, apart, active, &mut Vec::new(), steps) => {
                Forwards::Nothing
            }
            _ => Forwards::Part,
        }
    }

    /// Whether a node is the parameter itself, also through bindings and casts that keep the
    /// layout.
    fn is_parameter(&self, mut hir: HirId, parameter: Option<SymbolId>) -> bool {
        for _ in 0..CALLEE_DEPTH {
            match self.db.hir(hir) {
                Hir::Reference(symbol) => match self.db.symbol(*symbol) {
                    Symbol::Parameter(_) => return Some(*symbol) == parameter,
                    Symbol::Binding(binding) => hir = binding.value.hir,
                    _ => return false,
                },
                Hir::Cast(inner) if !cast_reinterprets(self.db, hir, *inner) => hir = *inner,
                _ => return false,
            }
        }
        false
    }

    /// The function that a callee is, if it's written as a lambda or by the function's name,
    /// also through bindings and casts that keep the layout.
    fn named_callee(&self, mut hir: HirId) -> Option<(SymbolId, &FunctionSymbol)> {
        for _ in 0..CALLEE_DEPTH {
            match self.db.hir(hir) {
                Hir::Reference(symbol) | Hir::Lambda(symbol) => match self.db.symbol(*symbol) {
                    Symbol::Function(function) => return Some((*symbol, function)),
                    Symbol::Binding(binding) => hir = binding.value.hir,
                    Symbol::Constant(constant) => hir = constant.value.hir,
                    _ => return None,
                },
                Hir::Cast(inner) if !cast_reinterprets(self.db, hir, *inner) => hir = *inner,
                _ => return None,
            }
        }
        None
    }

    /// Whether no run of the function is a part of evaluating the node, as far as it's written:
    /// every call in it, and in the functions that it calls, is of a function by its name, none
    /// of them the function itself, and no function is a value there that can run it. The
    /// parameters of a function that's called there hold what it's given, which is looked at
    /// too, so they're apart inside of its body, and only there. Any other parameter holds what
    /// isn't known here, unless it's one of `apart` or its type can't hold a condition: what a
    /// closure captured, or what the callee of a call that isn't followed makes up.
    ///
    /// `judged` are the functions whose return paths `forwards` is looking at, which this is
    /// asked for: a call of one of them isn't apart, since what it returns is the very thing
    /// that's being judged, and can be the function's result. `active` are the functions whose
    /// bodies this is inside of itself, which run nothing else when they're called again.
    fn is_apart(
        &self,
        root: HirId,
        symbol: SymbolId,
        apart: &[SymbolId],
        judged: &[SymbolId],
        active: &mut Vec<SymbolId>,
        steps: &mut usize,
    ) -> bool {
        let mut seen: HashSet<HirId> = HashSet::new();
        let mut stack = vec![root];
        while let Some(hir) = stack.pop() {
            if !seen.insert(hir) {
                continue;
            }
            let Some(left) = steps.checked_sub(1) else {
                return false;
            };
            *steps = left;
            let node = self.db.hir(hir);
            match node {
                Hir::Reference(reference) => match self.db.symbol(*reference) {
                    Symbol::Binding(binding) => stack.push(binding.value.hir),
                    Symbol::Constant(constant) => stack.push(constant.value.hir),
                    // A function that's a value there can be run by whatever it's given to, with
                    // anything: its body has to be apart with nothing known of its parameters
                    Symbol::Function(function) => {
                        let run = (symbol, judged);
                        if !self.is_value_apart(*reference, function, run, apart, active, steps) {
                            return false;
                        }
                    }
                    Symbol::Parameter(parameter)
                        if !apart.contains(reference) && may_hold_result(self.db, parameter.ty) =>
                    {
                        return false;
                    }
                    _ => {}
                },
                Hir::Lambda(lambda) => {
                    let run = (symbol, judged);
                    if let Symbol::Function(function) = self.db.symbol(*lambda)
                        && !self.is_value_apart(*lambda, function, run, apart, active, steps)
                    {
                        return false;
                    }
                }
                Hir::FunctionCall(call) => {
                    let Some((callee, function)) = self.named_callee(call.function) else {
                        return false;
                    };
                    if callee == symbol || judged.contains(&callee) {
                        return false;
                    }
                    if function.kind != FunctionKind::External && !active.contains(&callee) {
                        let mut inside = apart.to_vec();
                        inside.extend(&function.parameters);
                        active.push(callee);
                        let body = function.body;
                        let is_apart = self.is_apart(body, symbol, &inside, judged, active, steps);
                        active.pop();
                        if !is_apart {
                            return false;
                        }
                    }
                    stack.extend(&call.args);
                }
                _ => stack.extend(node.children()),
            }
        }
        true
    }

    /// Whether a function that's a value, rather than called where it's written, runs nothing
    /// of the function when it's called (see `is_apart`, which `run` is the function and the
    /// judged ones of).
    fn is_value_apart(
        &self,
        value: SymbolId,
        function: &FunctionSymbol,
        run: (SymbolId, &[SymbolId]),
        apart: &[SymbolId],
        active: &mut Vec<SymbolId>,
        steps: &mut usize,
    ) -> bool {
        let (symbol, judged) = run;
        if value == symbol || judged.contains(&value) {
            return false;
        }
        if function.kind == FunctionKind::External || active.contains(&value) {
            return true;
        }
        active.push(value);
        let is_apart = self.is_apart(function.body, symbol, apart, judged, active, steps);
        active.pop();
        is_apart
    }

    /// Remembers that a return path of a function, of whose result only one field is walked,
    /// outputs something of what the calls inside of it returned in the struct's other fields:
    /// `Out { coins: [coin, ...r.coins], asserts }` outputs the coins of every call and the
    /// assertions of the outermost one only. For each such call it's a read of the call's result
    /// on that path that keeps nothing by itself, so what the walked field asserts only counts
    /// if every way through the path keeps the field's own part of what that call returned, as
    /// in a function that's walked whole (see `exit_loop`). The other fields aren't walked for
    /// it: what a field holds that isn't output isn't examined. Which calls those are is read
    /// from what's written there (see `calls_reaching`).
    ///
    /// The same goes for the functions whose bodies the walk is inside of when it gets to this
    /// one: a helper that's called in a function's body can call the function again, twice, and
    /// return the coins of both calls and the assertions of one (`Out { coins: [...a.coins,
    /// ...b.coins], asserts: a.asserts }`). Those are reads of that function's result which only
    /// the helper's fields tell apart, so each of them is remembered with the calls that the walk
    /// went into to get here, as a read by the walked field is (`LoopRead::call`). What a
    /// parameter of the helper holds isn't counted for them: it's written where the helper is
    /// called, whose other fields are read there.
    fn read_other_fields(
        &mut self,
        symbol: SymbolId,
        others: &[HirId],
        callee_env: &Env,
        region: usize,
    ) {
        let mut bodies = self.loop_bodies.iter().chain(&self.call_bodies).rev();
        let Some(own) = bodies.find(|body| body.symbol == symbol) else {
            return;
        };
        // The function itself, and the functions that are written out around it, each with how
        // many calls the walk was inside of when it got to the body
        let mut walked = vec![(symbol, own.sites)];
        for body in self.call_bodies.iter().rev() {
            if walked.iter().all(|&(found, _)| found != body.symbol) {
                walked.push((body.symbol, body.sites));
            }
        }
        self.reaching.clear();
        for (walked, depth) in walked {
            let (sites, unknown) = self.calls_reaching(walked, others, callee_env);
            let around = self.sites.get(depth..).unwrap_or_default().to_vec();
            let sites = sites.into_iter().map(Some);
            for site in sites.chain((unknown && walked == symbol).then_some(None)) {
                self.loop_reads.push(LoopRead {
                    symbol: walked,
                    region,
                    path: None,
                    is_moved: false,
                    positions: self.positions.clone(),
                    call: (others[0], around.clone()),
                    site,
                    is_other: true,
                });
            }
        }
    }

    /// The calls that are written in the nodes, in the code of the function whose body they're
    /// in, whose results can hold something of what a run of the function returned: where a walk
    /// of the nodes would read the function's result (see `read_loop`), each read would be
    /// through one of them (`LoopRead::site`). That's a call of the function itself, a call of
    /// another function that can run it, also by a function that it's given, and a call that
    /// isn't followed and can run it. What a call is given is looked into for more of them, and
    /// so are the bodies of `for` loops, which are the function's own code. Follows what the
    /// output walk follows: an operation that computes an atom, such as a sum, outputs nothing
    /// of what it's computed from, so `total: r.total + xs.first` reads no call.
    ///
    /// The second value says whether the nodes can hold such a result in a way that no call
    /// accounts for: through a parameter, a function that isn't called there, or a call of
    /// another function that's being walked.
    fn calls_reaching(
        &mut self,
        symbol: SymbolId,
        roots: &[HirId],
        env: &Env,
    ) -> (Vec<HirId>, bool) {
        let db = self.db;
        // Finding a callee looks through casts, which this isn't a walk of
        let casts = self.casts.clone();
        let casts_lost = self.casts_lost;
        let mut sites: Vec<HirId> = Vec::new();
        let mut unknown = false;
        // The functions that are written out and being walked
        let around: Vec<SymbolId> = (self.call_bodies.iter())
            .map(|body| body.symbol)
            .filter(|walked| self.visiting.contains(walked))
            .collect();
        // Each node with whether it's in what a call is given, where a function that's passed
        // on is the call's to run
        let mut seen: HashSet<(HirId, bool)> = HashSet::new();
        let mut stack: Vec<(HirId, bool)> = roots.iter().map(|&root| (root, false)).collect();
        while let Some((hir, given)) = stack.pop() {
            if !seen.insert((hir, given)) {
                continue;
            }
            match db.hir(hir) {
                Hir::Reference(reference) => match db.symbol(*reference) {
                    Symbol::Binding(binding) => stack.push((binding.value.hir, given)),
                    Symbol::Constant(constant) => stack.push((constant.value.hir, given)),
                    Symbol::Parameter(_) => {
                        // PROTOTYPE: not through a function that's written out around it
                        let past: Vec<SymbolId> = around
                            .iter()
                            .copied()
                            .filter(|&found| found != symbol)
                            .collect();
                        unknown |= self
                            .functions_reached_past(&[hir], env, &past)
                            .contains(&symbol);
                    }
                    Symbol::Function(_) => {
                        unknown |= !given && self.functions_reached(&[hir], env).contains(&symbol);
                    }
                    _ => {}
                },
                Hir::Lambda(_) => {
                    unknown |= !given && self.functions_reached(&[hir], env).contains(&symbol);
                }
                Hir::FunctionCall(call) => {
                    // The parameters that what the call returns can hold something of, if
                    // that's known: what it's given for the others isn't output by it
                    let mut output: Option<HashSet<SymbolId>> = None;
                    let mut parameters: Vec<Option<SymbolId>> = Vec::new();
                    match self.visible_callee(call.function, env, CALLEE_DEPTH) {
                        Some((_, function, _))
                            if function
                                .name
                                .as_ref()
                                .is_some_and(|name| name.text() == "spread")
                                && db.hir_srcloc(function.body).is_none() => {}
                        Some((callee, ..)) if callee == symbol => sites.push(hir),
                        // Another function that's written out and being walked: the call is a
                        // read of that function's result, which `read_other_fields` remembers
                        // for it, and what it holds of this one's is kept or dropped along with
                        // it
                        Some((callee, ..)) if around.contains(&callee) => {}
                        Some((callee, function, callee_env)) if self.visiting.contains(&callee) => {
                            let reached = self.functions_reached(&[function.body], &callee_env);
                            unknown |= reached.contains(&symbol);
                        }
                        Some((_, function, _)) if function.kind == FunctionKind::Loop => {
                            stack.push((function.body, false));
                        }
                        // A function that only runs it by calling one of those isn't one that
                        // runs it, for the same reason. Which functions the call runs before it
                        // gets to one of them is the same whichever function is asked for, so
                        // it's looked up once (see `reaching`).
                        Some((callee, function, callee_env)) => {
                            if !self.reaching.contains_key(&hir) {
                                let body = [function.body];
                                let mut reached =
                                    self.functions_reached_past(&body, &callee_env, &around);
                                for (given, given_env, _) in self.functions_given(&call.args, env).0
                                {
                                    let given = [given];
                                    reached.extend(
                                        self.functions_reached_past(&given, &given_env, &around),
                                    );
                                }
                                self.reaching.insert(hir, reached);
                            }
                            if self.reaching[&hir].contains(&symbol) {
                                sites.push(hir);
                            }
                            if !self.outputs.contains_key(&callee) {
                                let found = self.parameters_output(&function);
                                self.outputs.insert(callee, found);
                            }
                            output.clone_from(&self.outputs[&callee]);
                            let indices = 0..call.args.len();
                            parameters =
                                (indices.map(|index| function.argument_parameter(index))).collect();
                        }
                        None => {
                            if self.functions_reached(&[hir], env).contains(&symbol) {
                                sites.push(hir);
                            }
                        }
                    }
                    for (index, &arg) in call.args.iter().enumerate() {
                        let is_output = output.as_ref().is_none_or(|output| {
                            let parameter = parameters.get(index).copied().flatten();
                            parameter.is_none_or(|parameter| output.contains(&parameter))
                        });
                        if is_output {
                            stack.push((arg, true));
                        }
                    }
                }
                Hir::Cast(inner)
                | Hir::Unary(UnaryOp::First | UnaryOp::Rest | UnaryOp::Plus, inner) => {
                    stack.push((*inner, given));
                }
                Hir::FieldAccess(access) if matches!(access.kind, FieldKind::Path(_)) => {
                    stack.push((access.value, given));
                }
                Hir::Const(expression) => {
                    stack.push((expression.result.unwrap_or(expression.value), given));
                }
                // The right operand as it is (see the output walk)
                Hir::Binary(BinaryOp::And | BinaryOp::Or, _, right) => stack.push((*right, given)),
                Hir::If(_, then, else_, _) => stack.extend([(*then, given), (*else_, given)]),
                Hir::Block(block) => {
                    for statement in block.reachable_statements() {
                        match statement {
                            Statement::Return(value, _) => stack.push((*value, given)),
                            Statement::If(statement) => stack.push((statement.then, given)),
                            Statement::Control(statement) => stack.push((statement.hir, given)),
                            _ => {}
                        }
                    }
                    stack.extend(block.reachable_body().map(|body| (body, given)));
                }
                Hir::List(_) | Hir::Pair(..) | Hir::Struct(_) => {
                    stack.extend(db.hir(hir).children().map(|child| (child, given)));
                }
                _ => {}
            }
        }
        self.casts = casts;
        self.casts_lost = casts_lost;
        sites.sort_unstable();
        sites.dedup();
        (sites, unknown)
    }

    /// The parameters of a function that what it returns can hold something of, as far as it's
    /// written: the ones that are reached from its body by what `calls_reaching` follows, which
    /// is what the output walk follows. A helper that only computes an atom from what it's
    /// given, such as a sum or a tree hash, outputs nothing of it, so `total: add(r.total, x)`
    /// reads no call, like `total: r.total + x`. What a function that's called there is given is
    /// followed for the parameters that it outputs in turn, whichever of its calls it's given
    /// by, and all of what a loop or a builtin is given. `None` if it isn't known: a function is
    /// a value there, which can return what it captured, or a callee isn't one of the puzzle's
    /// functions by its name.
    fn parameters_output(&self, function: &FunctionSymbol) -> Option<HashSet<SymbolId>> {
        let db = self.db;
        let mut output: HashSet<SymbolId> = HashSet::new();
        // What each parameter is given by the calls that are looked at
        let mut given: HashMap<SymbolId, Vec<HirId>> = HashMap::new();
        let mut seen: HashSet<HirId> = HashSet::new();
        let mut stack = vec![function.body];
        let mut steps = COLLECT_NODE_CAP;
        while let Some(hir) = stack.pop() {
            if !seen.insert(hir) {
                continue;
            }
            steps = steps.checked_sub(1)?;
            match db.hir(hir) {
                Hir::Reference(reference) => match db.symbol(*reference) {
                    Symbol::Binding(binding) => stack.push(binding.value.hir),
                    Symbol::Constant(constant) => stack.push(constant.value.hir),
                    Symbol::Parameter(_) => {
                        if output.insert(*reference) {
                            stack.extend(given.get(reference).into_iter().flatten());
                        }
                    }
                    Symbol::Function(_) => return None,
                    _ => {}
                },
                Hir::Lambda(_) | Hir::Program(_) => return None,
                Hir::FunctionCall(call) => {
                    let (_, callee) = self.named_callee(call.function)?;
                    if callee.kind == FunctionKind::External {
                        return None;
                    }
                    // A function that the compiler makes, such as a loop or the `spread`
                    // builtin, outputs what it's given in ways that aren't written out
                    let is_made =
                        callee.kind == FunctionKind::Loop || db.hir_srcloc(callee.body).is_none();
                    for (index, &arg) in call.args.iter().enumerate() {
                        let parameter = callee.argument_parameter(index)?;
                        if is_made || output.contains(&parameter) {
                            stack.push(arg);
                        }
                        given.entry(parameter).or_default().push(arg);
                    }
                    stack.push(callee.body);
                }
                Hir::Cast(inner)
                | Hir::Unary(UnaryOp::First | UnaryOp::Rest | UnaryOp::Plus, inner) => {
                    stack.push(*inner);
                }
                Hir::FieldAccess(access) if matches!(access.kind, FieldKind::Path(_)) => {
                    stack.push(access.value);
                }
                Hir::Const(expression) => {
                    stack.push(expression.result.unwrap_or(expression.value));
                }
                Hir::Binary(BinaryOp::And | BinaryOp::Or, _, right) => stack.push(*right),
                Hir::If(_, then, else_, _) => stack.extend([*then, *else_]),
                Hir::Block(block) => {
                    for statement in block.reachable_statements() {
                        match statement {
                            Statement::Return(value, _) => stack.push(*value),
                            Statement::If(statement) => stack.push(statement.then),
                            Statement::Control(statement) => stack.push(statement.hir),
                            _ => {}
                        }
                    }
                    stack.extend(block.reachable_body());
                }
                Hir::List(_) | Hir::Pair(..) | Hir::Struct(_) => {
                    stack.extend(db.hir(hir).children());
                }
                _ => {}
            }
        }
        Some(output)
    }

    /// The functions that are among the values of the nodes or inside of them, each with the
    /// node that it's written as, the environment that it's written in, and whether it's in
    /// what a call there is given: a lambda, a function by its name, also in a binding, a
    /// struct or a list, in what a parameter of a call being walked holds, or in what a call
    /// there returns if its type can hold a function. A function that's called there by its
    /// name isn't one of the values, but what it's given is looked into. The second value is
    /// unset if a function may be among them that isn't found: one that's returned by a call
    /// whose callee isn't one of the puzzle's functions by its name.
    fn functions_given(&self, roots: &[HirId], env: &Env) -> (Vec<GivenFunction>, bool) {
        let mut given: Vec<GivenFunction> = Vec::new();
        let mut is_complete = true;
        let mut seen: HashSet<(HirId, usize, bool)> = HashSet::new();
        let mut stack: Vec<GivenFunction> =
            (roots.iter().map(|&root| (root, env.to_vec(), false))).collect();
        while let Some((hir, env, is_given)) = stack.pop() {
            if !seen.insert((hir, env.last().map_or(0, |frame| frame.id), is_given)) {
                continue;
            }
            let node = self.db.hir(hir);
            match node {
                Hir::Reference(symbol) => match self.db.symbol(*symbol) {
                    Symbol::Binding(binding) => stack.push((binding.value.hir, env, is_given)),
                    Symbol::Constant(constant) => stack.push((constant.value.hir, env, is_given)),
                    Symbol::Function(function) if function.kind != FunctionKind::External => {
                        given.push((hir, env, is_given));
                    }
                    Symbol::Parameter(_) => {
                        if let Some((args, frame)) = lookup_arg(&env, *symbol) {
                            let caller = frame.caller.to_vec();
                            stack.extend(
                                args.into_iter().map(|arg| (arg, caller.clone(), is_given)),
                            );
                        }
                    }
                    _ => {}
                },
                Hir::Lambda(_) => given.push((hir, env, is_given)),
                // The field of a struct that's written out is that field's value
                Hir::FieldAccess(access) => {
                    let mut base = access.value;
                    for _ in 0..CALLEE_DEPTH {
                        match self.db.hir(base) {
                            Hir::Reference(symbol) => match self.db.symbol(*symbol) {
                                Symbol::Binding(binding) => base = binding.value.hir,
                                Symbol::Constant(constant) => base = constant.value.hir,
                                _ => break,
                            },
                            _ => break,
                        }
                    }
                    let written = match self.db.hir(base) {
                        Hir::Struct(initializer) if initializer.tail.is_none() => {
                            let mut fields = initializer.fields.iter();
                            fields.find(|field| field.name == access.name)
                        }
                        _ => None,
                    };
                    let value = written.map_or(access.value, |field| field.value);
                    stack.push((value, env, is_given));
                }
                Hir::FunctionCall(call) => {
                    let returns_function =
                        (self.db.hir_type(hir)).is_none_or(|ty| may_be_function(self.db, ty));
                    match self.named_callee(call.function) {
                        // What it returns is written in its body
                        Some((_, function)) if function.kind != FunctionKind::External => {
                            if returns_function {
                                stack.push((function.body, env.clone(), is_given));
                            }
                        }
                        Some(_) => is_complete &= !returns_function,
                        None => {
                            is_complete &= !returns_function;
                            stack.push((call.function, env.clone(), is_given));
                        }
                    }
                    stack.extend(call.args.iter().map(|&arg| (arg, env.clone(), true)));
                }
                _ => stack.extend(node.children().map(|child| (child, env.clone(), is_given))),
            }
        }
        (given, is_complete)
    }

    /// Stops what a loop may not output from binding, once its body has been walked.
    ///
    /// The whole list is walked for an item, but only a loop that lists its results outputs all of
    /// them: a fold can drop what it has so far (`fold _acc = nil { [item] }`), so a signature in
    /// one item says nothing about the others.
    ///
    /// Likewise, the initial value and what an iteration builds are walked as if they're output
    /// whole, but a later iteration can output only a part of them (`fold acc = conditions
    /// { acc.rest }`). What's in them only binds if each iteration that outputs any of the result so
    /// far keeps the part that it's in where it is, or builds the same thing again.
    ///
    /// A function that calls itself is a loop that's written out: each call can output only a
    /// part of what the call inside of it returned (`let r = go(xs.rest); [mine, ...r.rest]`), so
    /// what its body asserts of the coin's amount is judged by the same rule. Nothing else is:
    /// what a recursive call is given is already reported as reaching the output unexamined.
    fn exit_loop(&mut self, symbol: SymbolId) {
        let Symbol::Function(function) = self.db.symbol(symbol) else {
            return;
        };
        if let Some(body) = self.call_bodies.pop_if(|body| body.symbol == symbol) {
            if self.reads_of(&body).next().is_some() {
                self.drop_unkept_assertions(&body, &function.parameters);
                self.drop_unkept_reads(&body);
                // They're the reads of no loop
                let mut index = 0;
                self.loop_reads.retain(|read| {
                    index += 1;
                    index <= body.reads || read.symbol != symbol
                });
            }
            return;
        }
        let Some(body) = self.loop_bodies.pop_if(|body| body.symbol == symbol) else {
            return;
        };
        if !body.is_map {
            self.drop_unkept(&body, &function.parameters);
        }
        self.move_inside(&body);
    }

    /// Stops what a fold doesn't keep from binding (see `exit_loop`).
    fn drop_unkept(&mut self, body: &LoopBody, parameters: &[SymbolId]) {
        let groups = self.read_groups(body);
        for index in body.candidates..self.candidates.len() {
            let candidate = &self.candidates[index];
            if !candidate.structure {
                continue;
            }
            let mut projections = candidate.projections.iter();
            let is_item = projections.any(|parameter| parameters.contains(parameter));
            // What an iteration builds is only the same as what the one before did if it doesn't
            // depend on the item, or on one of a loop inside of this one
            let is_same = candidate.taint.iter().all(|entry| {
                entry
                    .loop_root
                    .iter()
                    .all(|&(symbol, _)| self.loop_bodies.iter().any(|outer| outer.symbol == symbol))
            });
            let built_in = is_same.then_some(candidate.region);
            if is_item || !self.keeps(body, &groups, &candidate.positions, built_in) {
                self.candidates[index].structure = false;
            }
        }
        self.drop_unkept_assertions(body, parameters);
        self.drop_unkept_reads(body);
    }

    /// The same for what a body reads of the results of the bodies around it: the read is a
    /// part of this body's result, which a later iteration, or the call that this one was made
    /// by, outputs all or a part of. If that can drop the part, the read is of nothing that's
    /// known to be kept (`LoopRead::path`).
    ///
    /// What's read can be what a loop around it has so far, which each iteration reads again.
    /// What a function that's written out returned is another result for each call of it, so
    /// the iterations after the one that reads it have to keep it. That goes for a fold, and
    /// for a helper function that calls itself for the rest of a list, which is a fold that's
    /// written out: `[...go(first), ...rest_of(each(rest))]` drops the first condition of what
    /// `go` returned for every item but the first.
    fn drop_unkept_reads(&mut self, body: &LoopBody) {
        let groups = self.read_groups(body);
        for index in body.reads..self.loop_reads.len() {
            let read = &self.loop_reads[index];
            let is_loop = self
                .loop_bodies
                .iter()
                .any(|outer| outer.symbol == read.symbol);
            let built_in = is_loop.then_some(read.region);
            if read.symbol != body.symbol
                && read.path.is_some()
                && !self.keeps(body, &groups, &read.positions, built_in)
            {
                self.loop_reads[index].path = None;
            }
        }
    }

    /// The same for what's asserted of the coin's amount: an assertion that a later iteration,
    /// or the call that this one was made by, can drop doesn't tie the amount of a coin that it
    /// keeps.
    fn drop_unkept_assertions(&mut self, body: &LoopBody, parameters: &[SymbolId]) {
        let groups = self.read_groups(body);
        for index in body.asserted..self.asserted.len() {
            let record = &self.asserted[index];
            if !record.kept {
                continue;
            }
            let mut projections = record.projections.iter();
            let is_item = projections.any(|parameter| parameters.contains(parameter));
            let is_same = record.whole.taint.iter().all(|entry| {
                entry
                    .loop_root
                    .iter()
                    .all(|&(symbol, _)| self.loop_bodies.iter().any(|outer| outer.symbol == symbol))
            });
            // Nor if which value it is depends on one of them: an `if` on the item that picks
            // between two values from outside of the loop holds nothing of the item
            let is_same = is_same
                && record.reads.as_ref().is_some_and(|reads| {
                    reads.iter().all(|&read| self.is_read_outside(read, body))
                });
            let built_in = is_same.then_some(record.region);
            if is_item || !self.keeps(body, &groups, &record.positions, built_in) {
                self.asserted[index].kept = false;
            }
        }
    }

    /// Whether a value that's read from a parameter of the function is the same one in every
    /// iteration of the loop whose body was walked: the function isn't that loop, nor a loop
    /// inside of it, whose items are others each time that the body runs.
    fn is_read_outside(&self, read: SymbolId, body: &LoopBody) -> bool {
        if read == body.symbol {
            return false;
        }
        let is_loop = matches!(
            self.db.symbol(read),
            Symbol::Function(function) if function.kind == FunctionKind::Loop
        );
        !is_loop || self.loop_bodies.iter().any(|outer| outer.symbol == read)
    }

    /// If a loop adds something before its result so far, what was found in its body is output
    /// somewhere later in the loops around it.
    fn move_inside(&mut self, body: &LoopBody) {
        if !self.loop_reads[body.reads..]
            .iter()
            .any(|read| read.symbol == body.symbol && read.is_moved)
        {
            return;
        }
        for candidate in &mut self.candidates[body.candidates..] {
            candidate
                .positions
                .insert(body.positions, Position::Elsewhere);
        }
        for record in &mut self.asserted[body.asserted..] {
            record.positions.insert(body.positions, Position::Elsewhere);
        }
        for read in &mut self.loop_reads[body.reads..] {
            read.positions.insert(body.positions, Position::Elsewhere);
            let outer = (self.loop_bodies.iter().chain(&self.call_bodies))
                .rev()
                .find(|outer| outer.symbol == read.symbol);
            // What's read has to be the whole loop's result, not only a part of it
            let is_whole = outer.is_some_and(|outer| {
                let path = read.path.as_ref().map_or(0, Vec::len);
                path <= outer.path(&read.positions[..body.positions]).len()
            });
            if is_whole {
                read.is_moved = true;
            } else if read.symbol != body.symbol {
                read.path = None;
            }
        }
    }

    /// The reads of the result of the iteration before. There can be conditions in any of them, even
    /// if its type doesn't say so: one can be cast to a tuple or to a struct that isn't one, and
    /// `unchecked_cast` can even make it an `Int`.
    fn reads_of(&self, body: &LoopBody) -> impl Iterator<Item = &LoopRead> {
        self.loop_reads[body.reads..]
            .iter()
            .filter(|read| read.symbol == body.symbol)
    }

    /// The reads of the result of the iteration before, by the call whose result each one is of.
    /// A `for` loop calls itself once, so all of its reads are of one result. A function that's
    /// written out can call itself any number of times: what each of those calls returned is
    /// kept or dropped by itself, so the reads of each are judged apart (see `keeps`). A read by
    /// the other fields of a returned struct (see `read_other_fields`) counts for every call
    /// that's read through the call that it names, and by itself if there's none: then nothing
    /// of that call's result is kept. The call that it names is one in the function's own code,
    /// or one in a helper's that the walk went into from there, in which case it only counts for
    /// the reads that went the same way (see `read_other_fields`).
    fn read_groups(&self, body: &LoopBody) -> Vec<Vec<usize>> {
        let reads: Vec<usize> = (body.reads..self.loop_reads.len())
            .filter(|&index| self.loop_reads[index].symbol == body.symbol)
            .collect();
        let is_loop = matches!(
            self.db.symbol(body.symbol),
            Symbol::Function(function) if function.kind == FunctionKind::Loop
        );
        if is_loop {
            return vec![reads];
        }
        let mut groups: Vec<Vec<usize>> = Vec::new();
        for &index in &reads {
            let read = &self.loop_reads[index];
            if read.is_other {
                continue;
            }
            let same = groups
                .iter_mut()
                .find(|group| self.loop_reads[group[0]].call == read.call);
            match same {
                Some(group) => group.push(index),
                None => groups.push(vec![index]),
            }
        }
        let own = groups.len();
        for &index in &reads {
            let read = &self.loop_reads[index];
            if !read.is_other {
                continue;
            }
            let mut is_read = false;
            // The calls that lead to the one that it names, and that one
            let through: Vec<HirId> = read.call.1.iter().copied().chain(read.site).collect();
            for group in &mut groups[..own] {
                // Every read of a group is of the same call
                let member = &self.loop_reads[group[0]];
                let calls = member.call.1.iter().chain([&member.call.0]);
                if read.site.is_some() && calls.take(through.len()).eq(&through) {
                    group.push(index);
                    is_read = true;
                }
            }
            if !is_read {
                groups.push(vec![index]);
            }
        }
        groups
    }

    /// Whether every path through a loop's body that outputs any of the result of the iteration
    /// before keeps the part of it at the position, or builds the same part again in the region.
    /// That has to hold for each call whose result is read (see `read_groups`).
    fn keeps(
        &self,
        body: &LoopBody,
        groups: &[Vec<usize>],
        positions: &[Position],
        built_in: Option<usize>,
    ) -> bool {
        let part = body.path(positions);
        groups.iter().all(|group| {
            let regions = self.regions_reading(body, group, &part, built_in);
            group.iter().all(|&index| {
                let mut cursor = Some(self.loop_reads[index].region);
                while let Some(region) = cursor {
                    if regions.contains(&region) {
                        return true;
                    }
                    cursor = self.regions[region].parent;
                }
                false
            })
        })
    }

    /// The regions of a loop's body where every path keeps the part of the result of the iteration
    /// before, or goes through the region that it's built in, going by the reads given.
    fn regions_reading(
        &self,
        body: &LoopBody,
        reads: &[usize],
        part: &[Position],
        built_in: Option<usize>,
    ) -> HashSet<usize> {
        let mut regions: HashSet<usize> = built_in.into_iter().collect();
        let covers = |path: &[Position]| {
            path.len() <= part.len() && path.iter().zip(part).all(|(a, b)| a.covers(b))
        };
        // If an iteration adds something before the part, it's somewhere else in the next one, but
        // still in the whole list
        let moved = reads
            .iter()
            .map(|&index| &self.loop_reads[index])
            .filter(|read| read.is_moved)
            .filter_map(|read| read.path.as_ref())
            .filter(|path| covers(path))
            .map(Vec::len)
            .min()
            .unwrap_or(usize::MAX);
        for read in reads.iter().map(|&index| &self.loop_reads[index]) {
            if let Some(path) = &read.path
                && path.len() <= moved
                && covers(path)
            {
                regions.insert(read.region);
            }
        }
        // A path through a region goes through one of the branches of each group in it. A region
        // is always added after the one that it's in.
        let mut groups: HashMap<usize, bool> = HashMap::new();
        for id in (body.region + 1..self.regions.len()).rev() {
            let region = &self.regions[id];
            // The first branch of a group has the group's own id, so it's the last one seen
            if let Some(group) = region.group {
                let all = groups.entry(group).or_insert(true);
                *all &= region.raising || regions.contains(&id);
                if id == group && *all {
                    regions.extend(region.parent);
                }
            } else if !region.optional && regions.contains(&id) {
                regions.extend(region.parent);
            }
        }
        regions
    }

    /// A child region of `parent`, pushed onto the region tree.
    fn child_region(
        &mut self,
        parent: usize,
        group: Option<usize>,
        optional: bool,
        raising: bool,
    ) -> usize {
        let id = self.regions.len();
        self.regions.push(Region {
            parent: Some(parent),
            group,
            loop_body: false,
            loop_symbol: None,
            recursive: false,
            guaranteed_once: false,
            optional,
            raising,
            transparent: false,
            cut_arg: false,
            cut_arg_param: None,
        });
        self.referenced_params.push(HashSet::new());
        id
    }

    /// Marks the bodies being walked that a call that the output walk doesn't follow can run
    /// again (`Region::recursive`): a function that calls itself through a callee that an `if`
    /// chooses, or that's read out of a struct, is as much a loop as one that calls itself by
    /// name. The callee is one of the functions that `visible_callees` finds, each of which can
    /// call any function that its body refers to. If it can also be something that isn't
    /// found, anything may run again, so no two branches are told apart any more.
    ///
    /// Returns the functions that can run again whose bodies are being walked, the entrypoint's
    /// included: the call's result can be the result of any of them, which the body that's
    /// walked then outputs all or a part of (see `read_loop`). That's every one of them if the
    /// callee can be a function of the puzzle's own that isn't found. A callee from outside of
    /// the puzzle, such as a curried function, can only run what it's given. Loops aren't
    /// among them, since a loop only runs again inside of the function that it's written in.
    fn mark_reentered(&mut self, call: HirId, callee: HirId, env: &Env) -> Vec<SymbolId> {
        let mut walked: Vec<SymbolId> = Vec::new();
        for body in &self.call_bodies {
            if !walked.contains(&body.symbol) {
                walked.push(body.symbol);
            }
        }
        let (callees, elsewhere, lost) = self.visible_callees(callee, env);
        if elsewhere || callees.is_empty() {
            self.regions[0].recursive = true;
        }
        if lost {
            return walked;
        }
        let mut reached = self.functions_reached(&[call], env);
        for (symbol, function, callee_env) in &callees {
            reached.insert(*symbol);
            reached.extend(self.functions_reached(&[function.body], callee_env));
        }
        self.mark_reached(&reached);
        walked.retain(|symbol| reached.contains(symbol));
        walked
    }

    /// Marks the bodies being walked of the functions as ones that can run again.
    fn mark_reached(&mut self, reached: &HashSet<SymbolId>) {
        for index in 0..self.body_stack.len() {
            let (walked, root) = self.body_stack[index];
            if reached.contains(&walked) {
                self.regions[root].recursive = true;
            }
        }
        // One that's being walked without a body of its own, such as the entrypoint
        let has_body = |symbol: &SymbolId| self.body_stack.iter().any(|(body, _)| body == symbol);
        if (self.visiting.iter().chain([&self.entrypoint]))
            .any(|symbol| reached.contains(symbol) && !has_body(symbol))
        {
            self.regions[0].recursive = true;
        }
    }

    /// Every function whose body can run when one of the nodes is evaluated (see
    /// `reachable_symbols`), also through what a parameter holds where that's known: the
    /// arguments of the calls that are being walked, each in the environment that it's written
    /// in. A parameter of a function that isn't being walked holds what isn't known here.
    fn functions_reached(&self, roots: &[HirId], env: &Env) -> HashSet<SymbolId> {
        self.functions_reached_past(roots, env, &[])
    }

    /// The same, without what's only reached through a call of one of the functions in `stop`.
    fn functions_reached_past(
        &self,
        roots: &[HirId],
        env: &Env,
        stop: &[SymbolId],
    ) -> HashSet<SymbolId> {
        let mut functions: HashSet<SymbolId> = HashSet::new();
        let mut seen: HashSet<(HirId, usize)> = HashSet::new();
        let mut stack: Vec<(HirId, Vec<Rc<Frame>>)> =
            roots.iter().map(|&root| (root, env.to_vec())).collect();
        while let Some((root, env)) = stack.pop() {
            if !seen.insert((root, env.last().map_or(0, |frame| frame.id))) {
                continue;
            }
            let (found, parameters) = reachable_symbols(self.db, root, stop);
            functions.extend(found);
            for parameter in parameters {
                if let Some((args, frame)) = lookup_arg(&env, parameter) {
                    stack.extend(args.into_iter().map(|arg| (arg, frame.caller.to_vec())));
                }
            }
        }
        functions
    }

    /// The function a call targets, if its body is visible: a direct reference or lambda, or
    /// one reached through a binding, a constant, a cast, or a parameter holding a function
    /// value (walked to the argument it was called with). Returns the function, its symbol,
    /// and the environment depth the callee expression is written in — a lambda passed as an
    /// argument captures the environment it was defined in, not the call site's.
    fn visible_callee(
        &mut self,
        hir: HirId,
        env: &Env,
        depth: usize,
    ) -> Option<(SymbolId, FunctionSymbol, Vec<Rc<Frame>>)> {
        if depth == 0 {
            return None;
        }
        match self.db.hir(hir) {
            Hir::Reference(symbol) => match self.db.symbol(*symbol) {
                Symbol::Function(function) if function.kind != FunctionKind::External => {
                    Some((*symbol, function.clone(), env.to_vec()))
                }
                Symbol::Binding(binding) => self.visible_callee(binding.value.hir, env, depth - 1),
                Symbol::Constant(constant) => {
                    self.visible_callee(constant.value.hir, env, depth - 1)
                }
                Symbol::Parameter(_) => {
                    // The argument is walked in the environment it was written in, which is
                    // the depth recorded when the frame was built — not the current depth,
                    // which may include frames pushed after the argument was written.
                    let (args, frame) = lookup_arg(env, *symbol)?;
                    self.visible_callee(*args.first()?, &frame.caller, depth - 1)
                }
                _ => None,
            },
            Hir::Lambda(symbol) => match self.db.symbol(*symbol) {
                Symbol::Function(function) if function.kind != FunctionKind::External => {
                    Some((*symbol, function.clone(), env.to_vec()))
                }
                _ => None,
            },
            // A cast to a function type with another layout, such as a parameter whose fields are
            // in a different order, would read the arguments by the wrong names: the call is
            // reported as one that can't be seen into instead.
            Hir::Cast(inner) if !cast_reinterprets(self.db, hir, *inner) => {
                self.casts_lost |= see_cast(self.db, &mut self.casts, hir, *inner);
                self.visible_callee(*inner, env, depth - 1)
            }
            _ => None,
        }
    }

    /// The functions that a call's callee is one of, when `visible_callee` finds none but the
    /// body of some of them is visible, each with the environment that it's written in, and
    /// whether the callee can also be something else, whose body isn't. A function is found
    /// where it's chosen by an `if` or an early `return`, returned by a visible function, or
    /// read out of a struct, a tuple or a list that's written in the puzzle: by a field, by
    /// `first` and `rest`, through the struct that an update takes its other fields from, and
    /// through any of those again, so `h.ops.fee` and `(if f { a } else { b }).fee` are found.
    /// On a path that leads to anything else, such as a `#[curried]` function or one from the
    /// solution, the call is one that can't be seen into (see `unseen_call`). None are found
    /// if there are too many. Only the value of a call is found this way: the output walk still
    /// reports such a call as unexamined.
    ///
    /// The last value says whether what the callee can also be may be a function of the
    /// puzzle's own that the search lost track of, rather than only something from outside of
    /// it: a parameter of the entrypoint or an `extern fn`.
    fn visible_callees(&mut self, hir: HirId, env: &Env) -> (Vec<Callee>, bool, bool) {
        const CALLEES_CAP: usize = 8;
        // Deeper than `CALLEE_DEPTH`: each binding, field and call on the way is a step
        const CALLEES_DEPTH: usize = 32;
        let mut callees: Vec<Callee> = Vec::new();
        // What the callee can be besides the functions that are found: one of the puzzle's own
        // that the search lost track of, or something from outside of the puzzle
        let mut elsewhere = false;
        let mut outside = false;
        let mut steps = PREIMAGE_STEPS;
        let mut stack: Vec<CalleePath> = vec![(hir, env.to_vec(), Vec::new(), CALLEES_DEPTH)];
        // The nodes looked at, each with the fields to read from it and the most steps that a
        // path came to it with, and the ones that a path came to with none left
        let mut seen: HashMap<CalleeKey, usize> = HashMap::new();
        let mut given_up: Vec<CalleeKey> = Vec::new();
        while let Some((hir, env, mut fields, depth)) = stack.pop() {
            let key = (hir, env.last().map(|frame| frame.id), fields.clone());
            if depth == 0 {
                given_up.push(key);
                continue;
            }
            // Paths that lead to the same node, to read the same fields from, find the same
            // functions: without this, `if`s that each choose between two uses of the one
            // before double the paths at every level. A path that comes to the node with more
            // steps left can get further from it, though, so it's looked at again: a long path
            // that gives up below the node says nothing about a short one.
            if seen.get(&key).is_some_and(|&left| left >= depth) {
                continue;
            }
            seen.insert(key, depth);
            let Some(left) = steps.checked_sub(1) else {
                return (Vec::new(), true, true);
            };
            steps = left;
            let depth = depth - 1;
            // The same function is found once. One that captures what's around it, a lambda or
            // a loop, is another one in each environment that it's written in.
            let found = |callees: &mut Vec<Callee>,
                         symbol: SymbolId,
                         function: &FunctionSymbol,
                         captures: bool,
                         env: Vec<Rc<Frame>>| {
                let frame = env.last().map(|frame| frame.id);
                let known = callees.iter().any(|(other, _, other_env)| {
                    *other == symbol
                        && (!captures || other_env.last().map(|frame| frame.id) == frame)
                });
                if !known {
                    callees.push((symbol, function.clone(), env));
                }
            };
            match self.db.hir(hir).clone() {
                Hir::Reference(symbol) => match self.db.symbol(symbol) {
                    Symbol::Function(function)
                        if function.kind != FunctionKind::External && fields.is_empty() =>
                    {
                        let captures = function.kind == FunctionKind::Loop;
                        found(&mut callees, symbol, function, captures, env);
                    }
                    Symbol::Binding(binding) => {
                        stack.push((binding.value.hir, env, fields, depth));
                    }
                    Symbol::Constant(constant) => {
                        stack.push((constant.value.hir, env, fields, depth));
                    }
                    Symbol::Parameter(_) => match lookup_arg(&env, symbol) {
                        Some((args, frame)) if args.len() == 1 && !frame.is_loop => {
                            stack.push((args[0], frame.caller.to_vec(), fields, depth));
                        }
                        Some(_) => elsewhere = true,
                        // The entrypoint's own parameter: what the solution or the currier
                        // gives the puzzle
                        None => outside = true,
                    },
                    Symbol::Function(function) if function.kind == FunctionKind::External => {
                        outside = true;
                    }
                    _ => elsewhere = true,
                },
                Hir::Lambda(symbol) => match self.db.symbol(symbol) {
                    Symbol::Function(function)
                        if function.kind != FunctionKind::External && fields.is_empty() =>
                    {
                        found(&mut callees, symbol, function, true, env);
                    }
                    _ => elsewhere = true,
                },
                // As in `visible_callee`: a cast to another layout would read the arguments, or
                // the fields, by the wrong names
                Hir::Cast(inner) if !cast_reinterprets(self.db, hir, inner) => {
                    self.casts_lost |= see_cast(self.db, &mut self.casts, hir, inner);
                    stack.push((inner, env, fields, depth));
                }
                Hir::Const(expression) => {
                    let value = expression.result.unwrap_or(expression.value);
                    stack.push((value, env, fields, depth));
                }
                // A branch that raises has no value
                Hir::If(_, then, else_, _) => {
                    for branch in [else_, then] {
                        if !always_raises(self.db, branch, EXIT_DEPTH) {
                            stack.push((branch, env.clone(), fields.clone(), depth));
                        }
                    }
                }
                Hir::Block(block) => {
                    let mut exits = Vec::new();
                    returned_values(self.db, hir, &mut exits);
                    exits.extend(block.reachable_body());
                    if exits.is_empty() {
                        elsewhere = true;
                    }
                    for exit in exits.into_iter().rev() {
                        stack.push((exit, env.clone(), fields.clone(), depth));
                    }
                }
                // A field is read from what the base is, once that's found
                Hir::FieldAccess(access) if matches!(access.kind, FieldKind::Path(_)) => {
                    fields.push(access.name.clone());
                    stack.push((access.value, env, fields, depth));
                }
                Hir::Unary(UnaryOp::First, child) => {
                    fields.push("first".to_string());
                    stack.push((child, env, fields, depth));
                }
                Hir::Unary(UnaryOp::Rest, child) => {
                    fields.push("rest".to_string());
                    stack.push((child, env, fields, depth));
                }
                Hir::Struct(initializer) => match fields.pop() {
                    Some(name) => {
                        let written = initializer.fields.iter().find(|field| field.name == name);
                        if let Some(field) = written {
                            stack.push((field.value, env, fields, depth));
                        } else if let Some(tail) = &initializer.tail {
                            // A field that isn't written is the one of that name of the value
                            // that's updated (see `tail_fields`)
                            let base = match self.db.hir(tail.value) {
                                Hir::FieldAccess(access) if is_rest_step(&access.name) => {
                                    access.value
                                }
                                _ => tail.value,
                            };
                            fields.push(name);
                            stack.push((base, env, fields, depth));
                        } else {
                            elsewhere = true;
                        }
                    }
                    None => elsewhere = true,
                },
                Hir::Pair(first, rest) => match fields.pop().as_deref() {
                    Some("first") => stack.push((first, env, fields, depth)),
                    Some("rest") => stack.push((rest, env, fields, depth)),
                    _ => elsewhere = true,
                },
                // An item of a list that's written out, or what's read from what's spread
                // after its items
                Hir::List(list) => {
                    let (items, spread) = match list.items.split_last() {
                        Some((&last, items)) if !list.nil_terminated => (items, Some(last)),
                        _ => (list.items.as_slice(), None),
                    };
                    let mut index = 0;
                    let mut read = None;
                    while index < items.len() {
                        match fields.pop().as_deref() {
                            Some("rest") => index += 1,
                            Some("first") => {
                                read = Some(items[index]);
                                break;
                            }
                            _ => {
                                fields.clear();
                                break;
                            }
                        }
                    }
                    match (read, spread) {
                        (Some(item), _) => stack.push((item, env, fields, depth)),
                        (None, Some(spread)) if index == items.len() && !fields.is_empty() => {
                            stack.push((spread, env, fields, depth));
                        }
                        _ => elsewhere = true,
                    }
                }
                // What a visible function returns, with its parameters holding the arguments
                Hir::FunctionCall(call) => {
                    match self.visible_callee(call.function, &env, CALLEE_DEPTH) {
                        Some((symbol, function, mut callee_env))
                            if !self.visiting.contains(&symbol)
                                && !is_unchecked_cast(self.db, &function) =>
                        {
                            let frame = self.value_frame(
                                hir,
                                (symbol, &function, &callee_env),
                                &call.args,
                                &env,
                            );
                            callee_env.push(frame);
                            stack.push((function.body, callee_env, fields, depth));
                        }
                        _ => elsewhere = true,
                    }
                }
                _ => elsewhere = true,
            }
            if callees.len() > CALLEES_CAP {
                return (Vec::new(), true, true);
            }
        }
        // A path that ran out of steps at a node only leaves the callee unknown if no other
        // path got there with some left
        if given_up.iter().any(|key| !seen.contains_key(key)) {
            elsewhere = true;
        }
        (callees, elsewhere || outside, elsewhere)
    }

    /// The frame a call runs the callee's body in: each parameter mapped to the value of the
    /// argument it's called with, and to the argument itself (with the environment depth it's
    /// written in) so output-position references to the parameter can walk it in the caller's
    /// context.
    /// Push the loop root onto a value's taint and, recursively, onto the taint of every
    /// resolved field: a cons-built list reads its elements through `fields`, and an entry
    /// read from there must carry the same root as one read from the parameter directly,
    /// or loop induction compares roots that were never tagged (a signature over the first
    /// element of a cons-built list would appear to cover the rest).
    fn tag_loop_root(value: &mut Value, callee: SymbolId) {
        value.taint = value
            .taint
            .drain()
            .map(|mut entry| {
                entry.loop_root.push((callee, entry.path.clone()));
                entry
            })
            .collect();
        for alternative in &mut value.alternatives {
            for taint in [&mut alternative.taint, &mut alternative.inexact] {
                *taint = taint
                    .drain()
                    .map(|mut entry| {
                        entry.loop_root.push((callee, entry.path.clone()));
                        entry
                    })
                    .collect();
            }
        }
        for field in value.fields.values_mut() {
            Self::tag_loop_root(field, callee);
        }
    }

    fn call_frame(
        &mut self,
        callee: SymbolId,
        function: &FunctionSymbol,
        args: &[HirId],
        env: &Env,
    ) -> Rc<Frame> {
        self.next_frame_id += 1;
        let id = self.next_frame_id;
        let mut values = HashMap::new();
        let mut arg_map: HashMap<SymbolId, Arguments> = HashMap::new();
        let fixed = function.fixed_parameters();
        for (index, &parameter) in fixed.iter().enumerate() {
            if let Some(&arg) = args.get(index) {
                // Clean values are bound too: when the entrypoint calls itself, its parameters
                // would otherwise read as the solution's rather than as what's passed.
                let value = self.value_of(arg, env, FIELDS_DEPTH);
                values.insert(parameter, value);
                arg_map.insert(parameter, vec![arg]);
            }
        }
        if !function.nil_terminated
            && let Some(&rest) = function.parameters.get(fixed.len())
        {
            // A spread parameter holds the argument that's spread into it (`out(v, ...args)`),
            // as it is: its fields, and what it is on each path, are those of the argument, as
            // for any other parameter. A call has an argument for each parameter, so there's
            // only more than one in a program that doesn't compile: those are merged, and each
            // is recorded so conditions passed through it are examined too.
            let rest_args: Vec<HirId> = args.iter().skip(fixed.len()).copied().collect();
            let mut value = Value::default();
            if let &[arg] = rest_args.as_slice() {
                value = self.value_of(arg, env, FIELDS_DEPTH);
            } else {
                for &arg in &rest_args {
                    let arg_value = self.value_of(arg, env, FIELDS_DEPTH);
                    value.taint.extend(arg_value.taint.iter().cloned());
                    value.unknown |= arg_value.unknown;
                    value.opaque |= arg_value.opaque;
                    value.direct |= arg_value.direct;
                    value.computed |= arg_value.computed;
                    value.curried |= arg_value.curried;
                }
            }
            values.insert(rest, value);
            if !rest_args.is_empty() {
                arg_map.insert(rest, rest_args);
            }
        }
        // A compiler-generated loop's parameter holds the remaining list at each iteration:
        // tag its entries with the loop and the base path the iteration `rest`s insert after,
        // so bindings and uses that derive from it can be told apart from outer references
        // (see `Entry::loop_root` and `loop_binding_covers`).
        if function.kind == FunctionKind::Loop {
            for value in values.values_mut() {
                Self::tag_loop_root(value, callee);
                // Every item is read as the first one, in its own iteration
                let items = value.items();
                if items.len() > 2
                    && let Some(rest) = value.fields.get_mut("rest")
                {
                    let later = Value::join(items[1..].to_vec());
                    rest.fields = HashMap::from([("first".to_string(), later)]);
                }
                if items.len() > 1
                    && let Some(first) = value.fields.get_mut("first")
                {
                    *first = Value::join(items);
                }
            }
        }
        Rc::new(Frame {
            id,
            callee,
            visiting: self.visiting.clone(),
            is_loop: function.kind == FunctionKind::Loop,
            sites: self.sites.len(),
            values,
            args: arg_map,
            caller: env.into(),
        })
    }

    /// The value of a named field of a struct constructor the base resolves to, looking through
    /// bindings and casts. `None` when the base isn't a constructor that's visible here, or the
    /// cast reinterprets the layout so the field name means something else.
    /// Whether a callee expression is a known opaque call whose result `value_of` already
    /// reports: an external (a builtin such as `sha256`) or a function-typed parameter (an
    /// inner puzzle — conditions passed through it are roadmap 1.4's scope), looking through
    /// bindings and constants.
    fn callee_is_known_opaque(&self, hir: HirId, env: &Env) -> bool {
        let mut hir = hir;
        for _ in 0..CALLEE_DEPTH {
            match self.db.hir(hir) {
                Hir::Reference(symbol) => match self.db.symbol(*symbol) {
                    Symbol::Function(function) => {
                        return function.kind == FunctionKind::External;
                    }
                    Symbol::Parameter(_) => {
                        // A function-typed parameter is a known inner puzzle only when it is
                        // passed through: the argument it was called with is itself a
                        // parameter or an external (conditions passed through an inner puzzle
                        // are the `passthrough_conditions` lint's scope). An argument that
                        // computes the function — an if-expression, a call, a field access —
                        // makes the call's output unauditable, so it is not skipped: the
                        // caller fails closed and reports the arguments' solution data.
                        return match lookup_arg(env, *symbol) {
                            None => true,
                            Some((args, frame)) => args.iter().all(|&arg| {
                                self.is_passthrough_callee(arg, &frame.caller, CALLEE_DEPTH)
                            }),
                        };
                    }
                    Symbol::Binding(binding) => hir = binding.value.hir,
                    Symbol::Constant(constant) => hir = constant.value.hir,
                    _ => return false,
                },
                _ => return false,
            }
        }
        false
    }

    /// Whether a callee expression is a pass-through inner puzzle: a reference to an
    /// external, or to a parameter whose own argument is one, looking through bindings,
    /// constants and casts. Anything that computes the function is not a pass-through.
    fn is_passthrough_callee(&self, hir: HirId, env: &Env, depth: usize) -> bool {
        if depth == 0 {
            return false;
        }
        match self.db.hir(hir) {
            Hir::Reference(symbol) => match self.db.symbol(*symbol) {
                Symbol::Function(function) => function.kind == FunctionKind::External,
                Symbol::Parameter(_) => match lookup_arg(env, *symbol) {
                    None => true,
                    Some((args, frame)) => args
                        .iter()
                        .all(|&arg| self.is_passthrough_callee(arg, &frame.caller, depth - 1)),
                },
                Symbol::Binding(binding) => {
                    self.is_passthrough_callee(binding.value.hir, env, depth - 1)
                }
                Symbol::Constant(constant) => {
                    self.is_passthrough_callee(constant.value.hir, env, depth - 1)
                }
                _ => false,
            },
            Hir::Cast(inner) => self.is_passthrough_callee(*inner, env, depth - 1),
            _ => false,
        }
    }

    /// The named field of the struct a call returns, with the callee's environment: the field's
    /// value node, the environment to walk it in, and the callee (which the caller marks as
    /// being walked). Only clear cases are resolved — a visible callee whose body ends in the
    /// struct literal, through blocks and casts; anything else falls back to walking the call
    /// whole.
    /// Walk the field of a parameter's argument: a field access on a parameter outputs that
    /// field of the argument the parameter was called with, so the walk follows the argument's
    /// field with the structure flag preserved. Returns false when the base isn't a parameter
    /// reference, so the caller falls back to walking the base whole. Arguments that are
    /// themselves parameters are followed through; anything opaque is walked whole, uses only.
    #[allow(clippy::too_many_arguments)]
    fn walk_param_field(
        &mut self,
        read_as: &[ReadAs],
        base: HirId,
        (name, kind): (&str, &FieldKind),
        env: &Env,
        region: usize,
        structure: bool,
        depth: usize,
    ) -> bool {
        if depth == 0 {
            return false;
        }
        // What the field is read from can be narrowed too
        let mut base_as = Vec::new();
        let mut hir = base;
        for _ in 0..CALLEE_DEPTH {
            if let Some(ty) = self.db.hir_type(hir) {
                self.see_type(&mut base_as, ty);
            }
            match self.db.hir(hir) {
                Hir::Reference(symbol) => match self.db.symbol(*symbol) {
                    Symbol::Binding(binding) => {
                        self.see_type(&mut base_as, binding.value.ty);
                        hir = binding.value.hir;
                    }
                    Symbol::Constant(constant) => hir = constant.value.hir,
                    Symbol::Parameter(parameter) => {
                        self.see_type(&mut base_as, parameter.ty);
                        break;
                    }
                    _ => return false,
                },
                _ => return false,
            }
        }
        let Hir::Reference(symbol) = self.db.hir(hir) else {
            return false;
        };
        if !matches!(self.db.symbol(*symbol), Symbol::Parameter(_)) {
            return false;
        }
        let Some((args, frame)) = lookup_arg(env, *symbol) else {
            return false;
        };
        // A call in an argument is evaluated before the call, not inside the body, so it isn't
        // recursion: the arguments are walked with only what was being walked at the call.
        let visiting = std::mem::replace(&mut self.visiting, frame.visiting.clone());
        let sites = self.sites.split_off(frame.sites.min(self.sites.len()));
        let arg_env = &*frame.caller;
        for arg in args {
            // A list that's written in a const expression is read item by item too, as the
            // constants that its items are then
            let (written, evaluated) = self.written_arg(arg);
            match self.resolve_arg_field(written, name) {
                Some((fields, constant)) => {
                    let saved_const = self.in_const;
                    self.in_const |= constant || evaluated;
                    // A nil-terminated list node's `rest` resolves to its remaining element
                    // nodes, walked one by one rather than through the `List` arm that would
                    // mark them, so they are marked as items here (see `in_list_item`). A
                    // `first` resolution yields the single first element, walked in the
                    // position the field access itself is in, and the `rest` of a cons
                    // argument is the rest of the list — a list, not an item.
                    let saved = self.in_list_item;
                    let list_node = matches!(self.db.hir(written), Hir::List(_));
                    if list_node && name == "rest" {
                        self.in_list_item = true;
                        self.shape = Rc::new(Shape::Unknown);
                    }
                    // The rest of a list node is read as a list, but walked by its items
                    let list_type = self.db.hir_type(written);
                    let whole = Self::read_whole(read_as, kind);
                    for (index, field) in fields.into_iter().enumerate() {
                        if list_node && name == "rest" {
                            let mut path = vec![TypePath::Rest; index + 1];
                            path.push(TypePath::First);
                            let item = self.read_part(&whole, list_type, &path);
                            self.walk_same(&item, field, arg_env, region, structure);
                        } else {
                            self.walk_same(read_as, field, arg_env, region, structure);
                        }
                    }
                    self.in_list_item = saved;
                    self.in_const = saved_const;
                }
                None => {
                    if !self.walk_param_field(
                        read_as,
                        arg,
                        (name, kind),
                        arg_env,
                        region,
                        structure,
                        depth - 1,
                    ) {
                        let mut whole = Self::read_whole(read_as, kind);
                        whole.extend(base_as.iter().cloned());
                        // The argument is what the field is read from, not the item that the
                        // field is (see `field_base`)
                        self.field_base += 1;
                        self.walk_same(&whole, arg, arg_env, region, false);
                        self.field_base -= 1;
                        self.unresolved = true;
                    }
                }
            }
        }
        self.sites.extend(sites);
        self.visiting = visiting;
        true
    }

    /// What an argument is written as, for a read of a part of it: the node inside of the const
    /// expressions that it's written in, and whether one of them was evaluated, so that its parts
    /// are constants (see `in_const`). A list in a const expression is a list node like one
    /// that's written without `const`, which `resolve_field` doesn't look for.
    fn written_arg(&self, arg: HirId) -> (HirId, bool) {
        let mut hir = arg;
        let mut evaluated = false;
        for _ in 0..CALLEE_DEPTH {
            let Hir::Const(expression) = self.db.hir(hir) else {
                break;
            };
            evaluated |= is_evaluated(expression);
            hir = const_written(self.db, expression);
        }
        (hir, evaluated)
    }

    /// The values a field access on an argument literal denotes: a nil-terminated list's
    /// `first` and `rest`, or a struct or pair field resolved through constructors, bindings
    /// and non-reinterpreting casts.
    fn resolve_arg_field(&mut self, arg: HirId, name: &str) -> Option<(Vec<HirId>, bool)> {
        match self.db.hir(arg) {
            Hir::List(list) if list.nil_terminated => match name {
                "first" => list.items.first().map(|item| (vec![*item], false)),
                "rest" => Some((list.items.iter().skip(1).copied().collect(), false)),
                _ => None,
            },
            _ => (self.resolve_field(arg, name)).map(|(field, constant)| (vec![field], constant)),
        }
    }

    fn call_result_field(&mut self, hir: HirId, name: &str, env: &Env) -> Option<ResultField> {
        // Follow bindings, constants and non-reinterpreting casts to the call, the same chain
        // resolve_field walks, so `let out = build(..); out.conditions` resolves too.
        let mut hir = hir;
        // Whether the call is written inside of a const expression that was evaluated
        let mut constant = false;
        for _ in 0..CALLEE_DEPTH {
            match self.db.hir(hir) {
                Hir::Reference(symbol) => match self.db.symbol(*symbol) {
                    Symbol::Binding(binding) => hir = binding.value.hir,
                    Symbol::Constant(item) => hir = item.value.hir,
                    _ => break,
                },
                Hir::Cast(inner) if !cast_reinterprets(self.db, hir, *inner) => {
                    self.casts_lost |= see_cast(self.db, &mut self.casts, hir, *inner);
                    hir = *inner;
                }
                Hir::Const(expression) => {
                    constant |= is_evaluated(expression);
                    hir = const_written(self.db, expression);
                }
                _ => break,
            }
        }
        let Hir::FunctionCall(call) = self.db.hir(hir) else {
            return None;
        };
        let (symbol, function, mut callee_env) =
            self.visible_callee(call.function, env, CALLEE_DEPTH)?;
        if self.visiting.contains(&symbol) {
            return None;
        }
        let mut casts = Casts::new();
        let fields = returned_struct_fields(self.db, &mut casts, function.body, name, EXIT_DEPTH)?;
        self.casts_lost |= !casts.is_empty();
        self.casts.extend(casts);
        // What the call is given is a constant too
        let saved = self.in_const;
        self.in_const |= constant;
        let frame = self.call_frame(symbol, &function, &call.args, env);
        self.in_const = saved;
        callee_env.push(frame);
        Some((fields, callee_env, symbol, hir, constant))
    }

    /// The field, and whether it's written inside of a const expression that was evaluated, which
    /// it's walked as then (see `in_const`).
    fn resolve_field(&mut self, base: HirId, name: &str) -> Option<(HirId, bool)> {
        let mut constant = false;
        let field = self.resolve_field_inner(base, name, &mut constant)?;
        Some((field, constant))
    }

    fn resolve_field_inner(
        &mut self,
        base: HirId,
        name: &str,
        constant: &mut bool,
    ) -> Option<HirId> {
        rue_types::grow_stack(|| self.resolve_field_node(base, name, constant))
    }

    fn resolve_field_node(
        &mut self,
        base: HirId,
        name: &str,
        constant: &mut bool,
    ) -> Option<HirId> {
        match self.db.hir(base) {
            Hir::Struct(initializer) => initializer
                .fields
                .iter()
                .find(|field| field.name == name)
                .map(|field| field.value),
            Hir::Reference(symbol) => match self.db.symbol(*symbol) {
                Symbol::Binding(binding) => {
                    self.resolve_field_inner(binding.value.hir, name, constant)
                }
                Symbol::Constant(item) => self.resolve_field_inner(item.value.hir, name, constant),
                _ => None,
            },
            Hir::Cast(inner) => {
                if cast_reinterprets(self.db, base, *inner) {
                    None
                } else {
                    self.casts_lost |= see_cast(self.db, &mut self.casts, base, *inner);
                    self.resolve_field_inner(*inner, name, constant)
                }
            }
            // A field of a const expression is what's written for it there, as the expression
            // is walked as what it's written as: the result has the same value in it, but not
            // the struct initializer of a condition
            Hir::Const(expression) => {
                *constant |= is_evaluated(expression);
                self.resolve_field_inner(const_written(self.db, expression), name, constant)
            }
            // A tuple's fields are positional
            Hir::Pair(first, rest) => match name {
                "first" => Some(*first),
                "rest" => Some(*rest),
                _ => None,
            },
            _ => None,
        }
    }
}

/// The value of a field that's read from a value: what the field resolves to through the value's
/// constructor, and anything else extends every path that the value may hold. A length isn't a
/// part of the value (`structural` is unset). The steps that the read is compiled to are noted
/// for the path that it extends (see `note_position`).
fn read_field(
    base: &Value,
    name: &str,
    is_struct: bool,
    structural: bool,
    (positions, steps): (&Positions, Option<&[TypePath]>),
) -> Value {
    if structural && let Some(field) = base.fields.get(name) {
        return field.clone();
    }
    let mut value = Value::default();
    // A projection extends the path precisely only when the base is a single parameter path
    // (possibly through constructors whose fields resolved). Anything else — a merged aggregate,
    // a call result, a constructed list — may hold several different values, so the projection
    // can't be attributed to a single path: non-structural.
    let distinct: HashSet<(SymbolId, Vec<String>)> = base
        .taint
        .iter()
        .map(|entry| (entry.parameter, entry.path.clone()))
        .collect();
    let precise = base.pure && distinct.len() <= 1;
    let name = viewed_name(name, base.view, is_struct);
    // What's inside of a pair is still read by the layout
    if !is_struct {
        value.view = base.view;
    }
    // Extending the path is only sound for a single precise projection chain (see
    // `Walker::project`); anything else keeps the base path, which can only over-report.
    let read = |entry: &Entry| {
        let mut path = entry.path.clone();
        if precise {
            path.push(name.clone());
            note_position(positions, entry.parameter, &entry.path, &path, steps);
        }
        Entry {
            parameter: entry.parameter,
            path,
            structural: structural && entry.structural && precise,
            loop_root: entry.loop_root.clone(),
        }
    };
    value.taint = base.taint.iter().map(&read).collect();
    value.unknown = base.unknown;
    value.opaque = base.opaque;
    value.direct = base.direct;
    // A length is computed from the value
    value.computed = base.computed || (!structural && base.curried);
    // A field only inherits the base's curried flag when the base carries no solution data at
    // all, or the base is vouched for by a curried callee (see `Walker::project`).
    value.curried = base.curried && (base.taint.is_empty() || base.vouched);
    value.vouched = base.vouched;
    value.pure = precise && structural;
    value.bare = base.bare && structural;
    value.inexact = base.inexact || (structural && !precise && !base.taint.is_empty());
    value.split_projection(read_paths(&base.alternatives, read, structural));
    if value.inexact {
        value
            .alternatives
            .iter_mut()
            .for_each(Alternative::set_inexact);
    }
    value
}

/// The field of a struct type that's laid out at the start of the path, with how much of the path
/// leads to it and its type, if that's a single one. `None` if the type isn't a struct, or the
/// path stops short of a field.
fn struct_field_at(
    db: &Database,
    ty: TypeId,
    path: &[TypePath],
) -> Option<(String, usize, Option<TypeId>)> {
    let mut current = ty;
    for _ in 0..FIELDS_DEPTH {
        match db.ty(current) {
            Type::Ref(inner) => current = *inner,
            Type::Alias(alias) => current = alias.inner,
            Type::Apply(apply) => current = apply.inner,
            Type::Struct(struct_) => {
                let shape = struct_.shape();
                let (name, field_path) =
                    struct_
                        .fields
                        .iter()
                        .enumerate()
                        .find_map(|(index, name)| {
                            let field_path = shape.path(index)?;
                            (!field_path.is_empty() && path.starts_with(&field_path))
                                .then(|| (name.clone(), field_path))
                        })?;
                let field_type = match types_at(db, struct_.inner, &field_path, &[]).0[..] {
                    [field_type] => Some(field_type),
                    _ => None,
                };
                return Some((name, field_path.len(), field_type));
            }
            _ => return None,
        }
    }
    None
}

/// The value of a field on one of the paths that a function returns by, and the values of the
/// other fields of the struct that's returned there (with what a struct update takes them from),
/// and whether that struct is written inside of a const expression that was evaluated.
type ReturnedField = (HirId, Vec<HirId>, bool);

/// A field of what a call returns (see `Walker::call_result_field`): its values on the callee's
/// return paths, the environment to walk them in, the callee, the call, and whether the call is
/// written inside of a const expression that was evaluated.
type ResultField = (Vec<ReturnedField>, Vec<Rc<Frame>>, SymbolId, HirId, bool);

/// The values of the named field of the struct literal a body returns, each with the struct's
/// other fields there (see `ReturnedField`), for every path the body
/// can return from — the final body and each early `return`. Looks through blocks,
/// if-expressions, casts that don't reinterpret the layout, and pairs (positional fields). Only
/// clear cases are resolved; anything else returns None — the caller then falls back to walking
/// the call whole, which can only over-report. Each path is returned separately so the caller
/// can walk them in sibling regions: a signature on one return path covers nothing on the
/// others, and bailing out whole rather than skipping a path keeps the analysis fail-closed.
fn returned_struct_fields(
    db: &Database,
    casts: &mut Casts,
    hir: HirId,
    name: &str,
    depth: usize,
) -> Option<Vec<ReturnedField>> {
    if depth == 0 {
        return None;
    }
    match db.hir(hir) {
        Hir::Struct(initializer) => {
            let field = initializer.fields.iter().find(|field| field.name == name)?;
            let others = initializer.fields.iter().filter(|other| other.name != name);
            let others = others.map(|other| other.value);
            let tail = initializer.tail.as_ref().map(|tail| tail.value);
            Some(vec![(field.value, others.chain(tail).collect(), false)])
        }
        Hir::Block(block) => {
            if !control_may_return(db, hir) {
                return returned_struct_fields(db, casts, block.reachable_body()?, name, depth - 1);
            }
            // Early returns: collect the named field from every return path.
            let mut fields = Vec::new();
            for statement in block.reachable_statements() {
                match statement {
                    Statement::Return(value, _) => {
                        fields.extend(returned_struct_fields(db, casts, *value, name, depth - 1)?);
                    }
                    Statement::If(statement) => {
                        if control_may_return(db, statement.then) {
                            fields.extend(returned_struct_fields(
                                db,
                                casts,
                                statement.then,
                                name,
                                depth - 1,
                            )?);
                        }
                    }
                    // A control chain's return paths can't be extracted reliably.
                    Statement::Control(statement) if statement.may_return => return None,
                    _ => {}
                }
            }
            if let Some(body) = block.reachable_body() {
                fields.extend(returned_struct_fields(db, casts, body, name, depth - 1)?);
            }
            if fields.is_empty() {
                // The block may return, but no path was collected: bail out rather than
                // silently examining only some of the paths.
                return None;
            }
            Some(fields)
        }
        Hir::If(_, then, else_, _) => {
            let mut fields = returned_struct_fields(db, casts, *then, name, depth - 1)?;
            fields.extend(returned_struct_fields(db, casts, *else_, name, depth - 1)?);
            Some(fields)
        }
        Hir::Cast(inner) => {
            if cast_reinterprets(db, hir, *inner) {
                None
            } else {
                see_cast(db, casts, hir, *inner);
                returned_struct_fields(db, casts, *inner, name, depth - 1)
            }
        }
        Hir::Pair(first, rest) => match name {
            "first" => Some(vec![(*first, vec![*rest], false)]),
            "rest" => Some(vec![(*rest, vec![*first], false)]),
            _ => None,
        },
        // What a const expression is written as (see `Walker::resolve_field_node`)
        Hir::Const(expression) => {
            let mut fields = returned_struct_fields(db, casts, expression.value, name, depth - 1)?;
            if is_evaluated(expression) {
                for field in &mut fields {
                    field.2 = true;
                }
            }
            Some(fields)
        }
        _ => None,
    }
}

/// A value the walk has looked at: the solution data it derives from, its fields resolved
/// through constructors and bindings, so that a field access on a parameter can be followed to
/// what the argument actually holds rather than extending every path the argument may hold, and
/// whether it's unknown — from somewhere the analysis can't see (an opaque call, a recursive
/// cut). Unknown flows are reported as uses, never bind, and make a key untrusted.
#[derive(Clone, Default)]
#[allow(clippy::struct_excessive_bools)] // each flag is a distinct path property
struct Value {
    taint: Taint,
    fields: HashMap<String, Value>,
    unknown: bool,
    /// Whether the value comes out of a call whose callee's body can't be seen, such as an inner
    /// puzzle: what it holds was chosen there. Unlike `unknown`, the result of a recursive call
    /// that's cut isn't. Carried wherever `unknown` is.
    opaque: bool,
    /// Whether the value holds solution data that didn't come out of such a call: a parameter of
    /// the entrypoint, or something that's built from one where the analysis can see it. An amount
    /// that's `opaque` without being `direct` is the callee's to choose; one that's both is
    /// computed by the puzzle with what the callee returned. Carried wherever `unknown` is.
    direct: bool,
    /// Whether something in the value is computed from a `#[curried]` parameter of the entrypoint:
    /// hashed, or derived from one in another way, rather than being one as it is (`bare`), a
    /// struct, tuple or list that holds one, or what a curried function returned (`vouched`).
    /// `Payment { puzzle_hash: treasury, amount }` holds a destination, and so does what's read
    /// from it once its fields aren't told apart; `Payment { puzzle_hash: sha256(mod_hash + ..),
    /// amount }` may hold the puzzle's own hash (see `Alternative::reads_curried`). Set by
    /// everything that derives a value from others (`set_computed`), and carried wherever
    /// `unknown` is.
    computed: bool,
    /// Whether the value is exactly a `#[curried]` parameter of the entrypoint or a part of one,
    /// rather than something that's computed from one: a curried puzzle hash is a destination
    /// that's fixed when the coin is created, while one that's hashed from curried values is the
    /// puzzle's own with the next coin's state (see `unchecked_recreates`). Kept by bindings,
    /// arguments, casts, projections, and an `if` whose branches all are; anything else that
    /// builds a value clears it.
    bare: bool,
    /// Whether the value derives from a `#[curried]` parameter of the entrypoint: something that
    /// whoever provides the solution can't choose. Carried wherever `unknown` is.
    curried: bool,
    /// Whether the value is the result of a call whose callee is itself curried and carries no
    /// solution data: the callee vouches for the result (a curried function vouches for its result), so projections
    /// inherit `curried` even when the arguments carry solution data. Distinguished from
    /// `curried` alone, which can come from a sibling field and must not vouch for unrelated
    /// fields.
    vouched: bool,
    /// The path-separated alternatives: one per path the value can take, each with its own
    /// taint and curried flag. Used by `unbound_announcement` to tell "an anchor and a
    /// solution value in the same hash" (bound, accepted) from "an anchor on one path and a
    /// solution value on another" (reported). The merged `taint` and `curried` above are
    /// kept for `malleable_condition`, which shares this walk.
    alternatives: Vec<Alternative>,
    /// Whether the value is exactly a parameter or a chain of projections on one, so a
    /// further projection extends the path precisely. Construction, calls, operations and
    /// conditionals clear it: their results can't be named by a field path, so projecting
    /// from them is non-structural.
    pure: bool,
    /// Whether the value is the result of a loop for the rest of its list, whose items are built
    /// the same way as the first one.
    repeats: bool,
    /// The layout that the value is read as, if it's not the one that it was given: a field that's
    /// read from it is only the same one as another that's read as the same layout.
    view: Option<u64>,
    /// Whether the value is a part of what its solution data names, and which part isn't known:
    /// it's read from a value whose fields aren't told apart, such as one that's cast to another
    /// layout, so `p.first` and `p.rest.first` both name all of the parameter that `p` is. For a
    /// use that's the safe side, since the whole parameter is reported. For what an assertion
    /// asserts it isn't: asserting one part would cover every other. The same goes for what a
    /// recursive call returns where it's cut: it's given all of its arguments' solution data,
    /// but the deeper calls can return any one of them. So an assertion of the coin's amount
    /// asserts none of that solution data (see `unchecked_recreates` and
    /// `Alternative::inexact`), and only ties what's built from the very value that it asserts.
    inexact: bool,
}

/// The cap on how many alternatives a value can carry before they're split into one
/// alternative per taint entry (fail closed: no entry can anchor another, so overflow can
/// only over-report, never silence a finding).
const ALTERNATIVES_CAP: usize = 64;

/// The cap on how many values the resolved fields of a value can hold.
const FIELD_NODE_CAP: usize = 1024;

/// The cap on how many nodes are looked at to find the paths of an announcement id.
const PREIMAGE_STEPS: usize = 512;

/// The cap on how many nodes `Walker::built_from` looks at for what one value is built from.
const BUILT_STEPS: usize = 2048;

impl Value {
    /// The alternatives of a value that isn't one of several depending on the path: a single
    /// alternative holding its own taint and curried flag.
    fn single_alternative(&self) -> Vec<Alternative> {
        vec![Alternative {
            taint: self.taint.clone(),
            curried: self.curried,
            bare: self.bare,
            vouched: self.vouched,
            pure: self.pure,
            opaque: self.opaque,
            direct: self.direct,
            computed: self.computed,
            reads_curried: false,
            inexact: if self.inexact {
                self.taint.clone()
            } else {
                Taint::new()
            },
        }]
    }

    /// The value is derived from what it's built from, rather than holding it: whatever is
    /// curried in it isn't a curried value as it is any more, on any path.
    fn set_computed(&mut self) {
        self.computed |= self.curried;
        for alternative in &mut self.alternatives {
            alternative.computed |= alternative.curried || alternative.reads_curried;
        }
    }

    /// What the value is on each path: its alternatives, or itself if it isn't one of several.
    fn paths(&self) -> Vec<Alternative> {
        if self.alternatives.is_empty() {
            self.single_alternative()
        } else {
            self.alternatives.clone()
        }
    }

    /// The value isn't a path of projections on a parameter any more, on any path.
    fn clear_pure(&mut self) {
        self.pure = false;
        for alternative in &mut self.alternatives {
            alternative.pure = false;
        }
    }

    /// Set the alternatives from the merged taint and curried flag, for values that aren't
    /// one of several depending on the path.
    fn set_single_alternative(&mut self) {
        self.alternatives = self.single_alternative();
    }

    /// What's read from a value whose parts aren't told apart is any one of them, so what binds
    /// one of them doesn't bind the others: one alternative per entry.
    ///
    /// `base` holds what the value is read from on each path, with its taint already projected.
    /// The paths on which that's a `#[curried]` value with no solution data, or what a curried
    /// function returned, still are one: without them, a field of `if close { new_state } else {
    /// state }` would read as solution data alone, and the puzzle hash that's computed from it
    /// wouldn't be recognized as the coin's own. `unbound_announcement` skips curried paths, so
    /// this adds nothing for it; the last step keeps "every path is curried" as it was.
    fn split_projection(&mut self, base: Vec<Alternative>) {
        if self.curried {
            return;
        }
        let pure = self.pure;
        self.alternatives = split_entries(self.single_alternative());
        for alternative in &mut self.alternatives {
            alternative.pure = pure;
        }
        let split_only = self.alternatives.is_empty();
        for alternative in base {
            let kept =
                if alternative.curried && (alternative.taint.is_empty() || alternative.vouched) {
                    Alternative {
                        pure: false,
                        ..alternative
                    }
                } else if alternative.curried || alternative.reads_curried {
                    // No solution data of its own: the entries are above, one each. A path that
                    // only holds curried values as they are has no part that's computed from
                    // one, so what's read from it is a destination or solution data.
                    Alternative {
                        computed: alternative.computed,
                        reads_curried: true,
                        ..Alternative::default()
                    }
                } else {
                    continue;
                };
            if !self.alternatives.contains(&kept) {
                self.alternatives.push(kept);
            }
        }
        if split_only && !self.alternatives.is_empty() {
            self.alternatives.push(Alternative::default());
        }
    }

    /// Whether the value, its fields included, holds more than `limit` values.
    fn exceeds(&self, limit: usize) -> bool {
        let mut count = 0;
        let mut stack = vec![self];
        while let Some(value) = stack.pop() {
            count += 1;
            if count > limit {
                return true;
            }
            stack.extend(value.fields.values());
        }
        false
    }

    /// What a field of the value is, if it isn't resolved but the value has no solution data.
    fn clean_field(&self) -> Option<Value> {
        (self.taint.is_empty() && !self.unknown).then(|| {
            let mut field = Value {
                curried: self.curried,
                vouched: self.vouched,
                computed: self.computed,
                ..Value::default()
            };
            field.set_single_alternative();
            field
        })
    }

    /// Drop duplicates, and past the cap fall back to one alternative per entry of the paths
    /// that aren't curried: no entry can then anchor another, so it only over-reports.
    fn cap_alternatives(&mut self) {
        cap_alternatives(&mut self.alternatives);
    }

    /// The value of something that's one of several values, depending on the path: the fields
    /// that all of them have are joined as well, so a projection keeps the paths apart.
    fn join(values: Vec<Value>) -> Value {
        let mut values = values.into_iter();
        let Some(mut joined_value) = values.next() else {
            return Value::default();
        };
        joined_value.taint = derived(joined_value.taint);
        // Each path keeps what it is by itself in its alternatives
        if joined_value.alternatives.is_empty() {
            joined_value.set_single_alternative();
        }
        joined_value.pure = false;
        for mut value in values {
            if value.alternatives.is_empty() {
                value.set_single_alternative();
            }
            let (clean, other_clean) = (joined_value.clean_field(), value.clean_field());
            joined_value.curried = joined(&joined_value, &value);
            joined_value.vouched &= value.vouched;
            joined_value.bare &= value.bare;
            // Only if every path that has solution data is what a loop repeats
            joined_value.repeats = (joined_value.repeats || clean.is_some())
                && (value.repeats || other_clean.is_some());
            joined_value.unknown |= value.unknown;
            joined_value.opaque |= value.opaque;
            joined_value.direct |= value.direct;
            joined_value.computed |= value.computed;
            joined_value.taint.extend(derived(value.taint));
            joined_value.alternatives.extend(value.alternatives);
            joined_value.cap_alternatives();
            // A value without solution data, such as nil, has none in its fields either
            let mut fields = HashMap::new();
            for (name, field) in std::mem::take(&mut joined_value.fields) {
                if let Some(other) = value.fields.remove(&name).or_else(|| other_clean.clone()) {
                    fields.insert(name, Value::join(vec![field, other]));
                }
            }
            for (name, field) in std::mem::take(&mut value.fields) {
                if let Some(clean) = &clean {
                    fields.insert(name, Value::join(vec![clean.clone(), field]));
                }
            }
            joined_value.fields = fields;
            if joined_value.view != value.view {
                joined_value.view = None;
                joined_value.fields.clear();
            }
        }
        joined_value
    }

    /// The items of a list that's written out, and what's left once they can't be told apart.
    fn items(&self) -> Vec<Value> {
        let mut items = Vec::new();
        let mut list = self;
        while let Some(first) = list.fields.get("first") {
            items.push(first.clone());
            let Some(rest) = list.fields.get("rest") else {
                break;
            };
            list = rest;
        }
        // What's left is read like a part of a value whose parts aren't told apart (see
        // `read_field`): an item of it is any of what it holds, and may be what's curried in
        // it, or computed from that. A list with nothing from the solution has items too, if
        // it holds something curried or comes from where the analysis can't see.
        let holds = !list.taint.is_empty() || list.curried || list.computed || list.unknown;
        if !list.fields.contains_key("first") && holds {
            let mut rest = Value {
                taint: list.taint.clone(),
                unknown: list.unknown,
                opaque: list.opaque,
                direct: list.direct,
                computed: list.computed,
                curried: list.curried && (list.taint.is_empty() || list.vouched),
                vouched: list.vouched,
                bare: list.bare,
                inexact: list.inexact || !list.taint.is_empty(),
                ..Value::default()
            };
            // What a loop builds from the later items is bound by what it builds each from
            if list.repeats && !items.is_empty() {
                rest.alternatives = rest.single_alternative();
            } else {
                rest.split_projection(list.paths());
                rest.alternatives
                    .iter_mut()
                    .for_each(Alternative::set_inexact);
                if rest.alternatives.is_empty() {
                    rest.set_single_alternative();
                }
            }
            items.push(rest);
        }
        items
    }
}

/// One alternative per entry of each alternative: no entry can then anchor another. An entry
/// keeps what its path was (curried, vouched, out of a call that can't be seen into). A path
/// that's a parameter or a part of one has a single entry, so it still is one after the split:
/// without that, a puzzle hash that's the pinned value on one of more paths than the cap would
/// stop being recognized as the coin's own. A path with no solution data is kept as it is, so a
/// value that's curried, or fixed, on some path still is after the split.
fn split_entries(alternatives: Vec<Alternative>) -> Vec<Alternative> {
    let mut seen: HashSet<(Entry, [bool; 7], bool)> = HashSet::new();
    let mut split: Vec<Alternative> = Vec::new();
    for alternative in alternatives {
        if alternative.taint.is_empty() {
            let kept = Alternative {
                pure: false,
                ..alternative
            };
            if !split.contains(&kept) {
                split.push(kept);
            }
            continue;
        }
        let pure = alternative.pure && alternative.taint.len() == 1;
        let flags = [
            alternative.curried,
            alternative.vouched,
            alternative.opaque,
            alternative.direct,
            alternative.reads_curried,
            pure,
            alternative.computed,
        ];
        for entry in alternative.taint.iter().cloned() {
            let inexact = alternative.is_inexact(&entry);
            if seen.insert((entry.clone(), flags, inexact)) {
                split.push(Alternative {
                    curried: alternative.curried,
                    bare: false,
                    vouched: alternative.vouched,
                    pure,
                    opaque: alternative.opaque,
                    direct: alternative.direct,
                    computed: alternative.computed,
                    reads_curried: alternative.reads_curried,
                    inexact: inexact.then(|| entry.clone()).into_iter().collect(),
                    taint: std::iter::once(entry).collect(),
                });
            }
        }
    }
    split
}

/// How many alternatives differ in what `unbound_announcement` reads, which is what the cap is
/// about: the flags for `unchecked_recreate` don't bring a value to its cap any sooner.
fn distinct_alternatives(alternatives: &[Alternative]) -> usize {
    let mut distinct: Vec<&Alternative> = Vec::new();
    for alternative in alternatives {
        if !distinct
            .iter()
            .any(|kept| kept.curried == alternative.curried && kept.taint == alternative.taint)
        {
            distinct.push(alternative);
        }
    }
    distinct.len()
}

fn cap_alternatives(alternatives: &mut Vec<Alternative>) {
    let mut kept: Vec<Alternative> = Vec::new();
    for alternative in alternatives.drain(..) {
        if !kept.contains(&alternative) {
            kept.push(alternative);
        }
    }
    *alternatives =
        if distinct_alternatives(&kept) > ALTERNATIVES_CAP || kept.len() > ALTERNATIVES_CAP * 4 {
            split_entries(kept)
        } else {
            kept
        };
}

/// The paths of a value that a part is read from, as the paths of the part: the same solution
/// data, read the way `read` reads an entry. A length isn't a part (`structural` is unset), so it
/// isn't the curried value that it's the length of.
fn read_paths(
    alternatives: &[Alternative],
    read: impl Fn(&Entry) -> Entry,
    structural: bool,
) -> Vec<Alternative> {
    alternatives
        .iter()
        .map(|alternative| Alternative {
            taint: alternative.taint.iter().map(&read).collect(),
            inexact: alternative.inexact.iter().map(&read).collect(),
            bare: alternative.bare && structural,
            computed: alternative.computed || (!structural && alternative.curried),
            ..alternative.clone()
        })
        .collect()
}

/// What a path is once something is built from it: not a parameter or a part of one any more.
fn built(mut alternatives: Vec<Alternative>) -> Vec<Alternative> {
    for alternative in &mut alternatives {
        alternative.bare = false;
        alternative.vouched = false;
        alternative.pure = false;
    }
    alternatives
}

/// The alternatives of something that's built from both values: every combination of paths.
fn combine(a: Vec<Alternative>, b: Vec<Alternative>) -> Vec<Alternative> {
    if a.is_empty() {
        return built(b);
    }
    if b.is_empty() {
        return built(a);
    }
    if a.len() * b.len() > ALTERNATIVES_CAP * 4 {
        let mut all = a;
        all.extend(b);
        return built(split_entries(all));
    }
    let mut combined = Vec::new();
    for x in &a {
        for y in &b {
            combined.push(Alternative {
                taint: x.taint.iter().chain(&y.taint).cloned().collect(),
                curried: x.curried || y.curried,
                bare: false,
                vouched: false,
                pure: false,
                opaque: x.opaque || y.opaque,
                direct: x.direct || y.direct,
                computed: x.computed || y.computed,
                reads_curried: x.reads_curried || y.reads_curried,
                // What either one holds, both do together
                inexact: (x.inexact.iter().filter(|marked| !y.holds(marked)))
                    .chain(y.inexact.iter().filter(|marked| !x.holds(marked)))
                    .cloned()
                    .collect(),
            });
        }
    }
    cap_alternatives(&mut combined);
    combined
}

/// Separates a field's name in a path from the layout that it's read by (see `Value::view`).
const VIEW_MARK: char = '\0';

/// The name of a field in a path. If the value is read as another layout than the one it was given,
/// that's part of the name. The parts of a pair are the same ones however it's read, but not the same
/// as the fields that a struct can have with those names.
fn viewed_name(name: &str, view: Option<u64>, is_struct: bool) -> String {
    match view {
        Some(view) if is_struct => format!("{name}{VIEW_MARK}{view:x}"),
        Some(_) => format!("{name}{VIEW_MARK}"),
        None => name.to_string(),
    }
}

/// How a part of a value that `reach` is following is read. An atom among other data isn't
/// conditions, whatever they're cast to.
fn part_reading(db: &Database, reading: Reading, part: HirId) -> Reading {
    if value_type(db, part).is_some_and(|ty| is_atom_type(db, ty)) {
        Reading::Own
    } else {
        reading
    }
}

/// Whether a projection reads what's left of a struct after its first fields (`{rest 1}`), which
/// is what a struct that's updated takes its other fields from.
fn is_rest_step(name: &str) -> bool {
    name.starts_with('{')
}

/// The steps with another one that's applied before them.
fn with_step(steps: &[Step], name: &str) -> Vec<Step> {
    let mut steps = steps.to_vec();
    steps.push(Step {
        name: name.to_string(),
        exact: true,
    });
    steps
}

/// What a value that's written as a tuple, list or struct has at the path, looking through the ones
/// that are written inside of it, each with the rest of the path that's still to be read from it.
/// It's more than one value if the path is to several fields of a struct.
fn literal_parts<'a>(
    db: &Database,
    hir: HirId,
    path: &'a [TypePath],
) -> Vec<(HirId, &'a [TypePath])> {
    let mut parts = Vec::new();
    let mut stack = vec![(hir, path)];
    while let Some((hir, path)) = stack.pop() {
        match (db.hir(hir), path) {
            (Hir::Pair(first, _), [TypePath::First, path @ ..]) => stack.push((*first, path)),
            (Hir::Pair(_, rest), [TypePath::Rest, path @ ..]) => stack.push((*rest, path)),
            (Hir::Struct(initializer), [_, ..]) => {
                let paths = field_paths(db, initializer.ty);
                for field in &initializer.fields {
                    let Some(field_path) = paths.get(&field.name) else {
                        continue;
                    };
                    if let Some(path) = path.strip_prefix(&field_path[..]) {
                        stack.push((field.value, path));
                    } else if field_path.starts_with(path) {
                        stack.push((field.value, &[]));
                    }
                }
                if let Some(tail) = &initializer.tail {
                    let before = vec![TypePath::Rest; initializer.fields.len()];
                    if let Some(path) = path.strip_prefix(&before[..]) {
                        stack.push((tail.value, path));
                    }
                }
            }
            (Hir::List(list), [..]) => {
                let index = path
                    .iter()
                    .take_while(|&&step| step == TypePath::Rest)
                    .count();
                let items = list.items.len() - usize::from(!list.nil_terminated);
                match &path[index..] {
                    [TypePath::First, path @ ..] if index < items => {
                        stack.push((list.items[index], path));
                    }
                    _ => parts.push((hir, path)),
                }
            }
            _ => parts.push((hir, path)),
        }
    }
    parts
}

/// The steps that read what's laid out at the path.
fn layout_steps(path: &[TypePath]) -> Vec<Step> {
    path.iter()
        .rev()
        .map(|step| Step {
            name: match step {
                TypePath::First => "first".to_string(),
                TypePath::Rest => "rest".to_string(),
            },
            exact: true,
        })
        .collect()
}

/// A path without the layouts that its fields are read by, to report it.
fn shown_path(path: &[String]) -> Vec<String> {
    path.iter()
        .map(|name| name.split(VIEW_MARK).next().unwrap_or(name).to_string())
        .collect()
}

/// One call's frame: the parameters mapped to the values they're called with, and to the
/// arguments themselves. The frames form a chain, innermost last, so a loop or lambda captures
/// the values of the function it's defined in.
struct Frame {
    /// A unique id, so memo keys can name the environment.
    id: usize,
    /// The function that's called.
    callee: SymbolId,
    /// The functions being walked where the call is, which its arguments are walked with: a call
    /// in an argument is evaluated before the call, not inside the body. Removing only the callee
    /// isn't enough, since the reference may be inside a loop or lambda that captures the
    /// parameter, and the argument can reach the same one again.
    visiting: HashSet<SymbolId>,
    /// Whether the callee is a loop, whose parameters hold something else each iteration.
    is_loop: bool,
    /// How many calls the walk was inside of where the call is (see `Walker::sites`).
    sites: usize,
    values: HashMap<SymbolId, Value>,
    /// Parameters mapped to the arguments they're called with. A spread parameter has several.
    args: HashMap<SymbolId, Arguments>,
    /// The environment the arguments are written in, so they can be walked in the caller's
    /// context. It isn't always a prefix of the environment the frame is in: a lambda runs in
    /// the one it was defined in, which can be shorter than its caller's.
    caller: Rc<Env>,
}

/// The parameters of the functions being walked, mapped to the values and arguments they're
/// called with.
type Env = [Rc<Frame>];

/// The value of a parameter, looking through the frame chain.
fn lookup(env: &Env, symbol: SymbolId) -> Option<&Value> {
    env.iter().rev().find_map(|frame| frame.values.get(&symbol))
}

/// The arguments a parameter was called with.
type Arguments = Vec<HirId>;

/// The arguments a parameter was called with, and the frame that holds them, looking through the
/// frame chain.
fn lookup_arg(env: &Env, symbol: SymbolId) -> Option<(Arguments, Rc<Frame>)> {
    env.iter()
        .rev()
        .find_map(|frame| Some((frame.args.get(&symbol)?.clone(), frame.clone())))
}
