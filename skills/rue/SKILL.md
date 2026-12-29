---
name: rue
description: Write, build and test Chia puzzles in Rue, a typed language that compiles to CLVM. Use this skill whenever a task involves .rue files, Rue.toml, or the rue CLI.
---

# Rue

Rue is a typed language for Chia puzzles (CLVM programs). A project is a `Rue.toml` plus a
source directory; a single `.rue` file can be built directly.

## The working loop

1. Write or edit `.rue` code.
2. `rue build` — compiles and prints the CLVM program as text (`-x`/`--hex` for hex). Add
   `--format json` for one JSON object per record on stderr: `diagnostic` records have `code`,
   `severity`, `file`, `range`, `message`, `notes`, `suggestions` (with their edits) and, when
   the diagnostic names a misspelled name, a `candidates` array of what it might have meant —
   copy a candidate, never guess a name. `test_failure`, `debug` and `error` records have their
   own shapes; `code` exists only on diagnostics. (The query commands below print their answer
   as one JSON record on stdout instead.)
3. `rue test` — runs every `test fn` in the project (same `--format json`). A test fails if it
   raises or returns anything but `nil`; there is no expected-failure marker, so to test a
   rejection, put the check in a helper returning `Bool` and assert on that, then confirm the
   rejection with `rue debug "$(rue build puzzle.rue)" "(solution)"`. With no tests, `rue test`
   prints nothing and exits 0 — green can mean nothing ran. Use `--max-cost <n>` to fail a
   test that runs over budget; in the rue repo each test's cost is also recorded in its `.yaml`
   snapshot.
4. Read the diagnostics, fix, repeat. `rue fmt` formats (it skips files with syntax errors).
   To ask the compiler a question instead of guessing: `rue check --allow-holes` while sketching —
   a `?` hole reports the type expected there and what's in scope as a warning, and `rue build`
   and `rue test` always refuse holes, so one can never reach a built program. Also:
   `rue info <file>:<line>:<col>` (what's at
   that position — type, signature, docs, definition), `rue type <file> <name>`,
   `rue eval <file> <constant>` (its value, as CLVM) and `rue doc <name>` (a standard-library
   item's signature and docs, e.g. `rue doc CreateCoin`). All take `--format json`; `rue doc`
   works anywhere, even outside a project, while the other three need one that compiles.
5. `rue attack puzzle.rue` — searches for solutions that break a property and prints each one
   with the conditions it produced and a `rue debug` command that replays it. Built in:
   `malleable` (two solutions are accepted for the same coin with the same signatures and
   different conditions), `overspend` (a spend that needs no signature creates more than it
   asserts the coin holds) and `unsigned` (a spend is accepted without the signature that
   another spend of the same coin needs). Two spends are of the same coin unless they assert
   another id, parent, amount or birth, and what a spend asserts about its own coin isn't a
   difference between two spends of it (a birth also says that the coin has an age, which
   is). A second file adds your own: each exported function
   with one to three parameters is a property, called with the conditions, the solution and the
   curried values of every accepted spend (`export fn name(conditions: List<Condition>,
   solution: .., curried: ..) -> Bool`), and every other export is an example spend (the
   argument list, curried values first) that the search starts from. Exit `1` means a property
   was broken, `3` that none was and one was `not checked` on any spend: no solution was
   accepted (give an example), or a property of yours failed to run every time. "Not broken"
   means the search didn't break it, not that it holds; a search that stopped at
   `--max-total-cost` says so and still exits `0`. `--seed` repeats a run.
6. Exit codes: `0` accepted, `1` refused (errors or failed tests), `2` wrong call (bad flags,
   no project, version-pinned `Rue.toml`), `3` a budget ran out. In scripts, tell "false" (1)
   from "ran out of budget" (3).

`rue explain <code>` prints the cause and fix, where known, for one error code or lint name
(with lint groups); unknown codes get a "did you mean" suggestion. `references/errors.md` is the
full table of all 126 codes; `references/lints.md` lists all 56 lints and the groups, with
examples.

## A minimal project

`rue init my_puzzle` creates this (plus an `AGENTS.md` pointing back to this skill):

```toml
# Rue.toml
[compiler]
version = "0.13.1"
entrypoint = "puzzles"

[formatter]
max_width = 100
indent_width = 4
single_quote = false
```

```rue
// puzzles/main.rue
fn main() -> String {
    "Hello, world!"
}
```

The `version` pin matters: a different compiler version refuses with "Project version
mismatch" (exit 2). Add a test to check it:

```rue
test fn says_hello() {
    assert main() == "Hello, world!";
}
```

## A minimal puzzle

A puzzle's `main` takes curried values and solution values in one parameter list. Mark the curried
ones with `#[curried]` — they are fixed when the coin is created — so every unmarked parameter is
treated as chosen by whoever provides the solution. The marker is allowed on `main` at the top
level of any file and on any exported function, in any file — the main file of a project
(`main.rue` at the top, or the file itself when compiled alone) can re-export an export and build
it as the program. Marked parameters must come first (currying
fills the parameter list from the left), and a spread parameter can't be marked. The marker
never changes the compiled program, but analyses use it to draw the trust boundary. A puzzle's `main`
often takes the solution as a spread parameter (`...solution: Any`). Declared types on the
solution are not checked at run time, so guard what you rely on. Conditions (`CreateCoin`,
`AggSigMe`, `AssertMyCoinId`, …) are in the prelude and need no import. A puzzle with no signature
condition can be spent by anyone — the example below is such a puzzle; add an `AggSigMe` with the
key curried in to restrict who can spend it:

```rue
const DESTINATION: Bytes32 = sha256("destination");

fn main(...solution: Any) -> List<Condition> {
    assert solution is (Any, Any);
    let first = solution.first;
    assert first is Int;
    assert first == 1;
    [CreateCoin { puzzle_hash: DESTINATION, amount: 100 }]
}
```

## Rue is not Rust

- **Lists are walked, not indexed.** There is no `list[i]`. Guard against `nil`, then
  destructure — or walk with `.first`/`.rest`. Iterate with `for x in list { ... }` and
  accumulate with `for x in list fold acc = init { ... }`. Indexing works on bytes.

```rue
fn head(list: List<Any>) -> Any {
    if list is nil {
        return nil;
    }
    let [first, ...rest] = list;
    first
}

fn main() -> Any {
    head([1, 2, 3])
}
```
- **Every byte and operator costs.** The puzzle runs on every node; keep puzzles small, avoid
  big literals and repeated work, and bound the cost with `rue test --max-cost`.
- **Conditions you did not build are someone else's choice.** Solution values used as conditions,
  and what an inner puzzle returns, reach the output as they are unless you sign them or look at
  them — sign solution conditions with an `AggSig*` over their `tree_hash`, and check or rebuild
  an inner puzzle's conditions (a `for` loop over the list) before returning them. The
  `malleable_condition` and `passthrough_conditions` lints flag both.
- **An announcement is seen by every spend in the block.** An assertion means only what its id
  says: compute the announcer from a `#[curried]` value, and put this coin's pinned id in the
  message — otherwise whoever provides the solution can satisfy the assertion with an announcement
  of their own, or replay one made for another spend. The `unbound_announcement` lint flags this.
- **A puzzle only knows what its coin holds if it asserts it.** The amount, puzzle hash and id in
  the solution are claims until an `AssertMy*` condition makes the chain check them, and a
  signature doesn't: whoever signs can claim an amount the coin doesn't hold. A coin that creates
  itself again computes the new amount from an amount it asserts with `AssertMyAmount`, or with
  `AssertMyCoinId` over a `coinid`. The `unchecked_recreate` lint flags a recreation that doesn't.
- **A singleton is one coin because of three rules together.** A layer that wraps the odd output
  of its inner puzzle has to wrap only an odd output, raise on a second one, and assert its own
  amount and that it's odd — otherwise an even coin with the full puzzle hash, which is left
  unwrapped, can be spent as the singleton too. Use `std::singleton` and the shape of
  `examples/puzzles/singleton.rue`; the `singleton_parity` lint flags a layer that lacks the
  second or the third rule.
- **A signature covers the fee only if it covers what the coin holds.** The fee isn't written
  anywhere: it's the coin's amount minus the coins that are created. `AggSigMe` signs for one
  coin. `AggSigPuzzle`, `AggSigParent`, `AggSigParentPuzzle` and `AggSigUnsafe` sign for every
  coin with that puzzle or that parent, or for any coin at all, whatever it holds, so the same
  signature spends one that holds more and the difference is a fee that anyone can take. With
  one of those four, assert the amount and sign it too, or create a coin with what's left
  (`my_amount - spent`). The `unsigned_fee` lint flags one that does neither; a fee that the
  solution chooses and nothing signs is reported by `malleable_condition`.
- **Declared types on solution values are not checked at run time.** A `main(solution: MyType)`
  trusts the caller, and a guard that only repeats the declared type (`assert amount is Int` on
  an `Int`) compiles to nothing — the declaration is trusted. Make the check real by casting
  through `Any`: `assert (amount as Any) is Int` fails the spend on a malformed value. The
  `unchecked_shape` lint warns when a solution value is compared against nil without such a
  guard, because that comparison is compiled to a truthiness test a pair passes.
- No reassignment: `let` binds once. Use a new name or a function.
- Errors are values you `raise`; coins are created with conditions (`CreateCoin` etc.).

## What to copy

Paths are in the rue repository (https://github.com/xch-dev/rue), e.g.
`examples/puzzles/cat.rue` → `https://github.com/xch-dev/rue/blob/main/examples/puzzles/cat.rue`.

| Task | Start from |
| --- | --- |
| Any first program | `examples/hello_world.rue`, `examples/factorial.rue`, `examples/fizz_buzz.rue` |
| A coin that pays out to an inner puzzle | `tests/chia_puzzles/p2_puzzle_hash.rue`, `tests/chia_puzzles/p2_parent.rue` (the inner puzzle comes from the solution) |
| CAT (token) puzzle | `examples/puzzles/cat.rue`, `tests/chia_puzzles/cat_puzzles/` |
| Singleton | `examples/puzzles/singleton.rue`, plus the types in `crates/rue-compiler/src/std/singleton.rue` |
| Offers (trading) | `examples/puzzles/partial_offer.rue`, `crates/rue-compiler/src/std/offer.rue` |
| Royalty split | `examples/puzzles/royalty_split.rue` |
| Delegated conditions | `examples/puzzles/p2_delegated_conditions.rue` |
| Ports of the original chia_puzzles | `tests/chia_puzzles/*.rue` — compiler regression tests, not examples and not audited ("don't use them to secure real coins", see its README); they need their `.clsp.hex` files and `run.hex` to build |

`examples/puzzles/cat.rue` and `examples/puzzles/singleton.rue` each contain tests that are
expected rejections and fail under `rue test` by design — check the test's name before treating
a failure as a bug.

Warning: `examples/puzzles/` are educational and unaudited — don't secure real coins with them
without your own review.

## Where to read more

| You want | Read |
| --- | --- |
| An error message | `references/errors.md` (126 rows; search by message word, don't read whole) or `rue explain <code>` |
| A lint | `references/lints.md` (56 lints + groups + examples; same) or `rue lints` |
| Puzzle and standard-library patterns | `references/puzzles.md` |
| Standard-library sources | `crates/rue-compiler/src/std/*.rue` in the rue repo |
| Full language docs | https://rue-lang.com (repo: xch-dev/rue-docs) — not visible from inside a project, so this skill ships the essentials |

Reference files are tables: search them by heading or keyword instead of reading them whole, to
stay within your context budget.
