//! `rue doc` shows the documentation of the standard library, as the editor does on hover.

use std::process::Command;

use expect_test::{Expect, expect};

/// Runs `rue doc` in an empty directory, since it doesn't need a project.
fn run(name: &str) -> (bool, String, String) {
    let dir = tempfile::tempdir().unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_rue"))
        .args(["doc", name])
        .current_dir(dir.path())
        .output()
        .unwrap();
    (
        output.status.success(),
        String::from_utf8(output.stdout).unwrap(),
        String::from_utf8(output.stderr).unwrap(),
    )
}

#[allow(clippy::needless_pass_by_value)]
fn check(name: &str, expected: Expect) {
    let (success, stdout, stderr) = run(name);
    assert!(success, "{stderr}");
    expected.assert_eq(&stdout);
}

#[test]
fn functions() {
    check(
        "length",
        expect![[r#"
        // std/list.rue
        fn length<T>(list: List<T>) -> Int

        The number of items in the list.
    "#]],
    );
}

/// A variant is found by the name that the standard library exports it with.
#[test]
fn enum_variants() {
    check(
        "CreateCoin",
        expect![[r#"
        // std/conditions/types.rue
        CreateCoin = 51 { puzzle_hash: Bytes32, amount: Int, ...memos: Memos | nil }

        Creates a new coin with this coin as its parent. A spend can't create two coins with the
        same puzzle hash and amount, since they would have the same coin ID.
    "#]],
    );
}

#[test]
fn builtins() {
    check(
        "sha256",
        expect![[r#"
            fn sha256(value: Bytes) -> Bytes32
            fn sha256(...values: List<Bytes>) -> Bytes32

            The SHA-256 hash of the bytes, or of several values joined together. It's computed when the program runs, even for a constant; `sha256_inline` computes it when compiling instead.
        "#]],
    );
    check(
        "Int",
        expect![[r#"
            type Int

            A signed integer of any size, stored as a big-endian two's complement atom. Arithmetic produces it with no unneeded leading bytes, but an `Int` from a solution isn't checked for them.
        "#]],
    );
    check(
        "List",
        expect![[r#"
        type List<T> = nil | (T, List<T>)

        A list of items of type `T`: either `nil`, or a pair of an item and the rest of the list.
    "#]],
    );
    check(
        "INFINITY_G1",
        expect![[r#"
        const INFINITY_G1: PublicKey

        The point at infinity on the G1 curve: the identity for adding public keys.
    "#]],
    );
}

/// A name that's both a module and a function is the function.
#[test]
fn modules() {
    check(
        "merkle",
        expect![[r#"
        // std/merkle.rue
        mod merkle

        Exports `MerkleProof`, `calculate_merkle_root`, `simplify_merkle_proof`
    "#]],
    );
    check(
        "std",
        expect![[r#"
        // std/std.rue
        mod std

        Exports `conditions`, `curry_tree_hash`, `list`, `merkle`, `offer`, `singleton`, `tree_hash`, `utils`
    "#]],
    );
    // This one is a directory
    check(
        "conditions",
        expect![[r#"
        mod conditions

        Exports `message_flags`, `opcodes`, `types`
    "#]],
    );
    let (_, stdout, _) = run("tree_hash");
    assert!(stdout.contains("fn tree_hash"), "{stdout}");
}

#[test]
fn unknown_names_fail() {
    let (success, stdout, stderr) = run("missing");
    assert!(!success);
    assert_eq!(stdout, "");
    assert!(stderr.contains("is named `missing`"), "{stderr}");
}
