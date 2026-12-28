# Puzzle variants: a corpus with must-fail variants (roadmap 0.6)

Most test programs in other ecosystems come with variants that must fail to prove, each for its own
reason, plus a harmless edit in the same place that must still pass. This directory is that corpus
for Rue. It catches a check that passes everything, and one that refuses everything.

## Layout

Each variant is a `<name>.rue` file here — a small edit of a base puzzle — with its own
`<name>.yaml` snapshot, exactly like any other test file, so `rue-tests` compiles it, runs its test
fns and checks the snapshot as usual (`--bless` to regenerate).

`corpus.yaml` next to them is the manifest: one entry per variant.

```yaml
variants:
  - name: cat.dropped-ring-assert   # tests/variants/cat.dropped-ring-assert.rue
    base: examples/puzzles/cat       # the base puzzle, path without extension from the repo root
    kind: broken                    # or: harmless, marker
    reason: "the assert rejecting ring-morph announcements is dropped"
    check: attack                   # the phase-1 check that must refuse this variant
    proof: rejects_a_ring_announcement  # optional, see below
    diagnostic: "is output as conditions as it is"  # optional, see below
    attack:                         # optional, for `check: attack`, see below
      property: malleable
      file: attack/p2_1_of_n.rue
      curried: 1
```

- **`kind: harmless`** — the edit changes nothing observable. The runner asserts the variant
  compiles and that its `program` in the snapshot is byte-identical to the base puzzle's, and
  that its diagnostics match the base puzzle's up to source locations (a lint that flags the base
  flags its harmless variants too). (The harmless variants here rename a local binding, neither
  of which may change the compiled program.)
- **`kind: marker`** — an annotation variant, such as one marking parameters `#[curried]`: the
  marker never changes the compiled program, but it can change diagnostics — that is its purpose
  — so only the program is compared, and the variant must still compile.
- **`kind: broken`** — the edit plants a specific bug, described by `reason`, that the check named
  by `check` (a later phase, e.g. `attack`) must refuse the variant for. The variant must still
  compile, and its program must differ from the base puzzle's (an edit that changes nothing — say,
  one only in a test helper — is not a bug). `proof` optionally names a test case of the base puzzle
  that the base refuses (`clvm_error`, the release refusal, in its snapshot) and the variant now
  accepts (an `output`), demonstrating the bug at run time today: the runner asserts exactly that
  flip. Not every broken variant has a `proof` yet — those without one are checked only for
  compiling to a changed program and naming a `check`.

  `check` may name a lint that exists today (such as `passthrough_conditions`) instead of a later
  phase's check. `diagnostic` optionally names text that a diagnostic of the variant contains and
  no diagnostic of the base puzzle contains: the runner asserts exactly that, which demonstrates
  the named check flags the variant and not the base. A `harmless` or `marker` variant has neither
  a `check`, a `proof`, a `diagnostic` nor an `attack`.

  `attack` says how `rue attack` refuses a variant whose check is `attack`: the `property` that
  the variant breaks (`malleable`, `overspend`, `unsigned`, or one from the file), the `file` of
  properties and examples that's given to it, from `attack/` here, and how many of the first
  parameters are `curried` where the puzzle doesn't mark them. The test
  `crates/rue-cli/tests/attack.rs` runs it on the variant, which must break the property, and
  on the base puzzle and its harmless variants, which must not. This runner only checks that
  the entry makes sense. Four of the `check: attack` variants (of `cat` and `partial_offer`)
  don't say how yet: a spend that those puzzles accept has to name the puzzle's own hash, which a
  file of examples can't compute.

## Adding a variant

1. Copy the base puzzle to `<base>.<what-the-edit-does>.rue` here, make the one-line edit, and copy
   any `.hex` files its `extern`s need (paths are relative to the file).
2. Add the manifest entry with `kind`, `reason` and, for broken variants, `check` and, when one
   exists, a `proof` case that the edit flips from refused to accepted.
3. `cargo run -p rue-tests --release -- --bless`, then inspect the diff and run without `--bless`.

With a `FILTER` argument, only the variants whose name contains it are checked (and the
file/entry matching is skipped, since the filter also selects the snapshot jobs).

## Using the corpus

- **Checks from later phases**: when a check (taint analysis, security lints) lands, it runs
  against every `kind: broken` variant and must refuse each one, naming the entry's `reason`;
  every `kind: harmless` variant must be accepted. The runner already pins the runtime half of
  that contract via `proof`, and `rue attack` is run as the `attack` entries say.
- **Scoring agents and the skill**: the same files grade tasks automatically — "write this
  puzzle from its description" (compare the program to the base snapshot), "find the bug" (the
  agent's answer must name the planted `reason` of a broken variant), "lower the cost" (the
  `total_cost` in the snapshot must drop without changing behavior).
