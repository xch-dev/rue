//! `singleton_parity` gives up on a function that takes more than its step budget, and says so.
//! It stops where the budget ran out, so it doesn't know what the rest of the function computes:
//! whether to say anything is decided by looking for a parity rule in all of the code instead.
//! A puzzle that can't have one is told nothing, and one whose rule comes after the point where
//! the budget ran out is still told that it wasn't judged.

use std::{fmt::Write, fs, process::Command};

const RUE: &str = env!("CARGO_BIN_EXE_rue");

/// How many calls of the helper it takes to run out of the budget, with room to spare.
const CALLS: usize = 1500;

const PRELUDE: &str = "
struct Layer {
    mod_hash: Bytes32,
    launcher_id: Bytes32,
}

struct Proof {
    parent_parent: Bytes32,
    parent_inner: Bytes32,
    parent_amount: Int,
}

struct Options {
    a: Int,
    b: Int,
    c: Int,
    d: Int,
    e: Int,
    f: Int,
    g: Int,
    h: Int,
}

inline fn layer_hash(layer: Layer, inner: Bytes32) -> Bytes32 {
    curry_tree_hash(layer.mod_hash, [tree_hash(layer), inner])
}

inline fn parent(layer: Layer, proof: Proof) -> Bytes32 {
    coinid(proof.parent_parent, layer_hash(layer, proof.parent_inner), proof.parent_amount)
}

// Eight options, each with a parity of its own: 256 paths, none of them about a coin.
fn option(o: Options) -> Bool {
    if o.a > 5 { assert o.a % 2 == 1; }
    if o.b > 5 { assert o.b % 2 == 1; }
    if o.c > 5 { assert o.c % 2 == 1; }
    if o.d > 5 { assert o.d % 2 == 1; }
    if o.e > 5 { assert o.e % 2 == 1; }
    if o.f > 5 { assert o.f % 2 == 1; }
    if o.g > 5 { assert o.g % 2 == 1; }
    if o.h > 5 { assert o.h % 2 == 1; }
    true
}

// Wraps every odd output, with nothing that limits it to one.
fn wrap_all(layer: Layer, conditions: List<Condition>) -> List<Condition> {
    if conditions is nil {
        return nil;
    }
    let condition = conditions.first;
    if condition is CreateCoin && condition.amount % 2 == 1 {
        return [
            CreateCoin { ...condition, puzzle_hash: layer_hash(layer, condition.puzzle_hash) },
            ...wrap_all(layer, conditions.rest),
        ];
    }
    [condition, ...wrap_all(layer, conditions.rest)]
}
";

/// A vault that recreates itself with the amount that it asserts, and has no parity rule.
const VAULT: &str =
    "CreateCoin { puzzle_hash: layer_hash(layer, proof.parent_inner), amount: my_amount }";

/// A layer that wraps every odd output of its inner puzzle and doesn't check its own amount.
const WRAP_ALL: &str = "...wrap_all(layer, inner_puzzle(...inner_solution))";

/// The puzzle: the helper is called `calls` times, and then the conditions are output.
fn source(calls: usize, output: &str) -> String {
    let mut source = format!(
        "#![allow(malleable_condition, unused_function)]\n{PRELUDE}\nfn main(\n    #[curried] layer: Layer,\n    #[curried] inner_puzzle: fn(...inner_solution: Any) -> List<Condition>,\n    proof: Proof,\n    my_amount: Int,\n    first: Options,\n    second: Options,\n    inner_solution: Any,\n) -> List<Condition> {{\n"
    );
    for _ in 0..calls {
        source.push_str("    assert option(first) & option(second);\n");
    }
    write!(
        source,
        "    [\n        AssertMyAmount {{ amount: my_amount }},\n        AssertMyParentId {{ parent_id: parent(layer, proof) }},\n        {output},\n    ]\n}}\n"
    )
    .unwrap();
    source
}

/// The `singleton_parity` warnings of the puzzle.
fn parity_warnings(source: &str) -> Vec<String> {
    let dir = tempfile::tempdir().unwrap();
    fs::write(dir.path().join("main.rue"), source).unwrap();
    let output = Command::new(RUE)
        .args(["check", "main.rue"])
        .current_dir(dir.path())
        .output()
        .unwrap();
    let text = format!(
        "{}{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    assert!(!text.contains("Error"), "{text}");
    text.lines()
        .filter(|line| line.starts_with("Warning[singleton_parity]"))
        .map(str::to_string)
        .collect()
}

#[test]
fn a_few_calls_are_judged() {
    assert!(parity_warnings(&source(10, VAULT)).is_empty());

    let warnings = parity_warnings(&source(10, WRAP_ALL));
    assert_eq!(warnings.len(), 2, "{warnings:#?}");
    assert!(
        warnings
            .iter()
            .any(|line| line.contains("nothing limits it to one"))
    );
    assert!(
        warnings
            .iter()
            .any(|line| line.contains("isn't required to be odd"))
    );
}

#[test]
fn the_budget_is_only_reported_where_a_parity_rule_can_be() {
    // The rule comes after the calls that use up the budget, so the pass never gets to it
    let warnings = parity_warnings(&source(CALLS, WRAP_ALL));
    assert_eq!(warnings.len(), 1, "{warnings:#?}");
    assert!(warnings[0].contains("step budget ran out"), "{warnings:#?}");

    // The same calls in a puzzle that reads no coin's amount and wraps nothing
    let warnings = parity_warnings(&source(CALLS, VAULT));
    assert!(warnings.is_empty(), "{warnings:#?}");
}
