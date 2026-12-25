# Rue

## README

Keep `README.md` short: what Rue is, installation, a quick start, the commands, the examples, the repository layout and how to contribute. The docs (https://rue-lang.com, in xch-dev/rue-docs) are the source of truth for language features, the standard library, lints, CLI flags, `Rue.toml` options and the language server, and they're updated from each release's PRs.

So a change that adds or changes a feature doesn't touch the README. Put the user-facing rules, with examples, in the PR description instead, which the docs update reads. Only edit the README when one of its own sections goes out of date, such as a new command, crate or contributor workflow.

## Agent skill

This repo ships an agent skill in Agent Skills format at `skills/rue/` (load `skills/rue/SKILL.md`):

| To write / do X | Read Y |
| --- | --- |
| Any Rue code | `skills/rue/SKILL.md` (working loop, minimal project, "Rue is not Rust") |
| An error message | `skills/rue/references/errors.md` (search by message word) or `rue explain-code <code>` |
| A lint | `skills/rue/references/lints.md` (search by name) or `rue lints` |
| A puzzle pattern (singleton, CAT, offers, curried hashes) | `skills/rue/references/puzzles.md` |
| A starting example | `examples/`, `examples/puzzles/`, `tests/chia_puzzles/` |

`skills/rue/references/errors.md` and `lints.md` are generated from the diagnostic and lint
registries (`rue-diagnostic/src/docs.rs`) and pinned by tests — regenerate with
`BLESS=1 cargo test -p rue-diagnostic` after changing codes, lints or their explanations.
