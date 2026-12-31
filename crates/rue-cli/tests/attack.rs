//! `rue attack`, checked on the small puzzles in `tests/attack/` and on the variants corpus
//! (`tests/variants/corpus.yaml`): every variant that says how it's attacked breaks the property
//! that it names, and its base puzzle and the base's harmless variants don't.

use std::{
    path::{Path, PathBuf},
    process::{Command, Output},
};

use expect_test::expect;
use serde::Deserialize;
use serde_json::Value;

const RUE: &str = env!("CARGO_BIN_EXE_rue");

/// The repository root, from this crate's manifest.
fn repo() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap()
}

/// The directory of the puzzles that are written for these tests.
fn puzzles() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/attack")
}

fn run(cwd: &Path, args: &[&str]) -> Output {
    Command::new(RUE)
        .args(args)
        .current_dir(cwd)
        // The human format is compared as plain text
        .env_remove("CLICOLOR_FORCE")
        .output()
        .unwrap()
}

fn stdout(output: &Output) -> String {
    String::from_utf8_lossy(&output.stdout).to_string()
}

fn stderr(output: &Output) -> String {
    String::from_utf8_lossy(&output.stderr).to_string()
}

/// Runs `rue attack` with the arguments and `--format json`, and returns its exit code and the
/// record that it prints.
fn attack(cwd: &Path, args: &[&str]) -> (Option<i32>, Value) {
    let mut all = vec!["attack"];
    all.extend(args);
    all.extend(["--format", "json"]);
    let output = run(cwd, &all);
    let text = stdout(&output);
    let record = serde_json::from_str(text.trim())
        .unwrap_or_else(|error| panic!("{args:?}: {error}\n{text}\n{}", stderr(&output)));
    (output.status.code(), record)
}

/// Runs `rue attack` on an export of one of the tests' puzzles.
fn attack_export(file: &str, export: &str, more: &[&str]) -> (Option<i32>, Value) {
    let mut args = vec![file, "--export", export];
    args.extend(more);
    attack(&puzzles(), &args)
}

/// How many runs a record says were refused for a reason.
fn refused(record: &Value, reason: &str) -> u64 {
    record["refused"][reason].as_u64().unwrap_or_default()
}

/// The status of a property in a record: `broken`, `not_broken`, `not_applicable` or
/// `not_checked`.
fn status(record: &Value, property: &str) -> String {
    record["properties"]
        .as_array()
        .unwrap()
        .iter()
        .find(|entry| entry["name"] == property)
        .unwrap_or_else(|| panic!("no property `{property}` in {record}"))["status"]
        .as_str()
        .unwrap()
        .to_string()
}

fn statuses(record: &Value) -> Vec<String> {
    record["properties"]
        .as_array()
        .unwrap()
        .iter()
        .map(|entry| {
            format!(
                "{}={}",
                entry["name"].as_str().unwrap(),
                entry["status"].as_str().unwrap()
            )
        })
        .collect()
}

#[test]
fn each_built_in_property_is_broken_by_the_puzzle_written_for_it() {
    let dir = puzzles();

    for (file, expected) in [
        (
            "unsigned_amount.rue",
            [
                "malleable=broken",
                "overspend=not_broken",
                "unsigned=not_broken",
            ],
        ),
        (
            "pays_twice.rue",
            [
                "malleable=not_broken",
                "overspend=broken",
                "unsigned=not_applicable",
            ],
        ),
        (
            "optional_signature.rue",
            [
                "malleable=not_broken",
                "overspend=not_broken",
                "unsigned=broken",
            ],
        ),
    ] {
        let (code, record) = attack(&dir, &[file]);
        assert_eq!(statuses(&record), expected, "{file}");
        assert_eq!(code, Some(1), "{file}");
    }
}

#[test]
fn a_puzzle_that_signs_what_it_outputs_is_not_broken() {
    let (code, record) = attack(&puzzles(), &["signed_amount.rue"]);
    assert_eq!(
        statuses(&record),
        [
            "malleable=not_broken",
            "overspend=not_broken",
            "unsigned=not_broken"
        ]
    );
    assert_eq!(code, Some(0));
    assert!(record["accepted"].as_u64().unwrap() > 0);
    assert_eq!(record["runs"], 20_000);
}

#[test]
fn a_key_of_the_solution_is_the_attackers_unless_an_example_has_another() {
    // Every solution that the search makes up signs with a key of the attacker's own, so no
    // spend needs a signature that the attacker can't make, and nothing is reported
    let dir = puzzles();
    let (code, record) = attack(&dir, &["solution_key.rue", "--runs", "2000"]);
    assert_eq!(
        statuses(&record),
        [
            "malleable=not_broken",
            "overspend=not_broken",
            "unsigned=not_applicable"
        ],
        "{record}"
    );
    assert!(record["accepted"].as_u64().unwrap() > 0);
    assert_eq!(code, Some(0));

    // The key of an example is the owner's (here the key of the secret key 1): its spend
    // needs a signature, and the same coin is spent without one
    let example = format!(
        "(0x{} 0x97f1d3a73197d7942695638c4fa9ac0fc3688c4f9774b905a14e3a3f171bac586c55e83ff97a1aeffb3af00adb22c6bb)",
        "33".repeat(32)
    );
    let (code, record) = attack(
        &dir,
        &["solution_key.rue", "--runs", "2000", "--solution", &example],
    );
    assert_eq!(status(&record, "unsigned"), "broken", "{record}");
    assert_eq!(status(&record, "malleable"), "not_broken", "{record}");
    assert!(record["examples_refused"].as_array().unwrap().is_empty());
    assert_eq!(code, Some(1));
}

#[test]
fn nothing_accepted_is_a_budget_that_ran_out() {
    let dir = puzzles();
    let (code, record) = attack(&dir, &["locked.rue", "--runs", "500"]);
    assert_eq!(code, Some(3));
    assert_eq!(record["accepted"], 0);
    assert_eq!(
        statuses(&record),
        [
            "malleable=not_checked",
            "overspend=not_checked",
            "unsigned=not_checked"
        ]
    );

    // And the report says what to do about it
    let output = run(&dir, &["attack", "locked.rue", "--runs", "500"]);
    assert_eq!(output.status.code(), Some(3));
    assert!(stdout(&output).contains("No solution was accepted, so nothing was checked."));
    assert!(stdout(&output).contains("500 refused: the puzzle fails"));
}

#[test]
fn a_property_file_gives_properties_and_examples() {
    let (code, record) = attack(&puzzles(), &["vault.rue", "vault_properties.rue"]);
    assert_eq!(code, Some(1));
    // The example's key is one that the search would have made up for the attacker. It's the
    // owner's all the same, so the signature that covers the payout still counts.
    assert_eq!(
        statuses(&record),
        [
            "malleable=not_broken",
            "overspend=not_broken",
            "unsigned=not_broken",
            "pays_at_most_the_limit=broken"
        ]
    );
    // The coin is the example's
    assert_eq!(record["curried_sets"], 1);
    let witness = &record["properties"][3]["witnesses"][0];
    assert_eq!(witness["curried"][1], "100");
}

#[test]
fn properties_are_chosen_by_name() {
    let dir = puzzles();

    let (code, record) = attack(&dir, &["unsigned_amount.rue", "--skip", "malleable"]);
    assert_eq!(code, Some(0));
    assert_eq!(
        statuses(&record),
        ["overspend=not_broken", "unsigned=not_broken"]
    );

    let (code, record) = attack(
        &dir,
        &[
            "vault.rue",
            "vault_properties.rue",
            "--property",
            "pays_at_most_the_limit",
        ],
    );
    assert_eq!(code, Some(1));
    assert_eq!(statuses(&record), ["pays_at_most_the_limit=broken"]);
}

#[test]
fn a_breaking_solution_replays_with_rue_debug() {
    let dir = puzzles();

    for file in [
        "unsigned_amount.rue",
        "pays_twice.rue",
        "optional_signature.rue",
    ] {
        let (_, record) = attack(&dir, &[file]);
        let program = stdout(&run(&dir, &["build", file]));
        let mut replayed = 0;

        for property in record["properties"].as_array().unwrap() {
            for witness in property["witnesses"].as_array().into_iter().flatten() {
                let arguments = witness["arguments"].as_str().unwrap();
                let conditions: Vec<&str> = witness["conditions"]
                    .as_array()
                    .unwrap()
                    .iter()
                    .map(|condition| condition.as_str().unwrap())
                    .collect();

                // The command that's printed is the one that's run here
                let replay = witness["replay"].as_str().unwrap();
                assert_eq!(
                    replay,
                    format!("rue debug \"$(rue build {file})\" '{arguments}'"),
                    "{file}"
                );

                let output = run(&dir, &["debug", program.trim(), arguments]);
                assert_eq!(
                    stdout(&output).trim(),
                    format!("({})", conditions.join(" ")),
                    "{file}"
                );
                replayed += 1;
            }
        }

        assert!(replayed > 0, "{file}");
    }
}

#[test]
fn the_same_seed_finds_the_same_solutions() {
    let dir = puzzles();
    let first = run(&dir, &["attack", "unsigned_amount.rue", "--seed", "7"]);
    let again = run(&dir, &["attack", "unsigned_amount.rue", "--seed", "7"]);
    assert_eq!(stdout(&first), stdout(&again));
    assert!(!stdout(&first).is_empty());

    // Another seed finds other solutions, which break the same property
    let (code, record) = attack(&dir, &["unsigned_amount.rue", "--seed", "8"]);
    assert_eq!(code, Some(1));
    assert_eq!(status(&record, "malleable"), "broken");
}

#[test]
fn wrong_calls_exit_with_2() {
    let dir = puzzles();

    for (args, message) in [
        (
            &["attack", "vault.rue", "--property", "nope"][..],
            "There's no property `nope` (there's `malleable`, `overspend`, `unsigned`)",
        ),
        (
            &["attack", "vault.rue", "--curried", "9"][..],
            "`main` has 4 parameters that can be curried, not 9",
        ),
        (
            &["attack", "vault.rue", "not_a_property.rue"][..],
            "The property `counts` returns `Int`, and a property returns `Bool`",
        ),
        (
            &["attack", "vault.rue", "--export", "missing"][..],
            "Export `missing` not found",
        ),
        (
            &["attack", "vault.rue", "--solution", "(1 2"][..],
            "invalid solution",
        ),
        (
            &["attack", "vault_properties.rue"][..],
            "No `main` function found",
        ),
        (
            &[
                "attack",
                "vault.rue",
                "--skip",
                "malleable",
                "--skip",
                "overspend",
                "--skip",
                "unsigned",
            ][..],
            "No property is left to check",
        ),
        (
            &[
                "attack",
                "vault.rue",
                "--property",
                "malleable",
                "--skip",
                "malleable",
            ][..],
            "No property is left to check",
        ),
        (
            &["attack", "vault.rue", "four_parameters.rue"][..],
            "The property `reads_too_far` has 4 parameters, and a property has at most three",
        ),
        (
            &["attack", "vault.rue", "exports_nothing.rue"][..],
            "The property file `exports_nothing.rue` exports nothing",
        ),
        (
            &["attack", "vault.rue", "exports_a_module.rue"][..],
            "The property file exports the module `inner`",
        ),
    ] {
        let output = run(&dir, args);
        assert_eq!(
            output.status.code(),
            Some(2),
            "{args:?}: {}",
            stderr(&output)
        );
        assert!(
            stderr(&output).contains(message),
            "{args:?}: {}",
            stderr(&output)
        );
    }
}

#[test]
fn the_report_shows_the_solution_the_conditions_and_the_replay() {
    let output = run(&puzzles(), &["attack", "pays_twice.rue", "--runs", "200"]);
    assert_eq!(output.status.code(), Some(1));
    expect![[r#"
        Attacked `main` in pays_twice.rue: 204 runs, 144 accepted, 6 sets of curried values, seed 0
        malleable: not broken
        overspend: broken: the spend asserts that the coin holds 3 and creates coins that hold 6, and it needs no signature that an attacker can't make
            curried first = 0xb42ae02c59ca983f313d54b59c7f9cb86c908ce5702e24769eef38d9c351df13
            curried second = 0xd3df11302ba76b3c188d11e524b68620d09948c062d49e53cc8f1d9c1aa03513
            solution: (3)
            conditions (with those curried values):
              (73 3)
              (51 0xb42ae02c59ca983f313d54b59c7f9cb86c908ce5702e24769eef38d9c351df13 3)
              (51 0xd3df11302ba76b3c188d11e524b68620d09948c062d49e53cc8f1d9c1aa03513 3)
            replay: rue debug "$(rue build pays_twice.rue)" '(0xb42ae02c59ca983f313d54b59c7f9cb86c908ce5702e24769eef38d9c351df13 0xd3df11302ba76b3c188d11e524b68620d09948c062d49e53cc8f1d9c1aa03513 3)'
        unsigned: not applicable (no accepted spend needs a signature that an attacker can't make)
    "#]].assert_eq(&stdout(&output));
}

#[test]
fn spends_of_different_coins_are_not_compared() {
    // A coin has one birth and one amount, so spends that assert different ones are of
    // different coins: they're neither two solutions for one coin, nor one coin that's spent
    // with and without a signature
    for (export, expected) in [
        (
            "pays_per_block",
            [
                "malleable=not_broken",
                "overspend=not_broken",
                "unsigned=not_applicable",
            ],
        ),
        (
            "pays_per_second",
            [
                "malleable=not_broken",
                "overspend=not_broken",
                "unsigned=not_broken",
            ],
        ),
        (
            "dust",
            [
                "malleable=not_broken",
                "overspend=not_broken",
                "unsigned=not_broken",
            ],
        ),
    ] {
        let (code, record) = attack_export("coin_facts.rue", export, &[]);
        assert_eq!(statuses(&record), expected, "{export}");
        assert_eq!(code, Some(0), "{export}");
        assert!(record["accepted"].as_u64().unwrap() > 10_000, "{export}");
    }

    // Spends that can be of the same coin still are
    for (export, property) in [
        ("birth_and_unsigned_amount", "malleable"),
        ("either_way", "unsigned"),
        ("dust_of_any_coin", "unsigned"),
    ] {
        let (code, record) = attack_export("coin_facts.rue", export, &[]);
        assert_eq!(status(&record, property), "broken", "{export}");
        assert_eq!(code, Some(1), "{export}");
    }
}

#[test]
fn a_coin_id_is_the_id_of_one_parent_and_one_amount() {
    let file = "coin_facts.rue";
    let wrong_id = "the asserted coin id isn't of the asserted parent and amount";

    // A coin that's named by its id in one spend and by its parts in another is the same
    // coin only if the id is the id of those parts, and then both announce the same
    for seed in ["0", "1", "2", "3"] {
        let (code, record) = attack_export(file, "receipt", &["--seed", seed]);
        assert_eq!(
            statuses(&record),
            [
                "malleable=not_broken",
                "overspend=not_broken",
                "unsigned=not_applicable"
            ],
            "{seed}"
        );
        assert_eq!(code, Some(0), "{seed}");
        assert!(record["accepted"].as_u64().unwrap() > 10_000, "{seed}");

        // An id, a parent and an amount that one spend asserts are one coin's
        let (code, record) = attack_export(file, "overpays_with_a_wrong_id", &["--seed", seed]);
        assert_eq!(status(&record, "overspend"), "not_broken", "{seed}");
        assert_eq!(code, Some(0), "{seed}");
        assert!(refused(&record, wrong_id) > 1000, "{seed}: {record}");
        assert!(record["accepted"].as_u64().unwrap() > 1000, "{seed}");
    }

    // What else the two ways output is still compared: by the id twice, by the parts twice,
    // or once each
    let (code, record) = attack_export(file, "receipt_with_a_note", &[]);
    assert_eq!(status(&record, "malleable"), "broken");
    assert_eq!(code, Some(1));

    // And one coin that's named both ways is one coin: the unsigned spend is shown with the
    // signed one, whose id is the id of the unsigned one's parent and amount
    let (code, record) = attack_export(file, "signed_by_id_or_unsigned_by_parts", &[]);
    assert_eq!(status(&record, "unsigned"), "broken", "{record}");
    assert_eq!(code, Some(1));
    let unsigned = &record["properties"]
        .as_array()
        .unwrap()
        .iter()
        .find(|entry| entry["name"] == "unsigned")
        .unwrap()["witnesses"];
    let conditions = |index: usize| {
        unsigned[index]["conditions"]
            .as_array()
            .unwrap()
            .iter()
            .map(|condition| condition.as_str().unwrap().to_string())
            .collect::<Vec<_>>()
    };
    assert!(conditions(0)[0].starts_with("(71 "), "{unsigned}");
    assert!(conditions(1)[1].starts_with("(70 "), "{unsigned}");
}

#[test]
fn a_property_that_never_runs_is_not_checked() {
    let dir = puzzles();
    let args = [
        "signed_amount.rue",
        "failing_properties.rue",
        "--runs",
        "300",
    ];

    let (code, record) = attack(&dir, &args);
    assert_eq!(
        statuses(&record),
        [
            "malleable=not_broken",
            "overspend=not_broken",
            "unsigned=not_broken",
            "always_raises=not_checked",
            "raises_for_five=not_broken",
        ]
    );
    // Nothing is broken, and one property says nothing: that's not "not broken"
    assert_eq!(code, Some(3));
    let accepted = record["accepted"].as_u64().unwrap();
    assert!(accepted > 0);
    assert_eq!(record["property_errors"]["always_raises"], accepted);
    assert_eq!(record["property_checks"]["always_raises"], Value::Null);
    let failed = record["property_errors"]["raises_for_five"]
        .as_u64()
        .unwrap();
    assert!(failed > 0);
    assert_eq!(
        record["property_checks"]["raises_for_five"],
        accepted - failed
    );

    let mut human = vec!["attack"];
    human.extend(args);
    let output = run(&dir, &human);
    assert_eq!(output.status.code(), Some(3));
    let text = stdout(&output);
    assert!(
        text.contains("always_raises: not checked (it failed to run on every accepted spend)"),
        "{text}"
    );
    assert!(
        text.contains(&format!(
            "`raises_for_five` failed to run on {failed} of the {accepted} accepted spends that it was run on"
        )),
        "{text}"
    );

    // A property that runs on some spends was checked on those
    let (code, record) = attack(
        &dir,
        &[
            "signed_amount.rue",
            "failing_properties.rue",
            "--runs",
            "300",
            "--property",
            "raises_for_five",
        ],
    );
    assert_eq!(statuses(&record), ["raises_for_five=not_broken"]);
    assert_eq!(code, Some(0));
}

#[test]
fn what_the_chain_refuses_is_not_accepted() {
    for (export, reason) in [
        (
            "key_off_the_curve",
            "a public key isn't a point of the curve",
        ),
        ("key_at_infinity", "a public key isn't a point of the curve"),
        ("message_to_no_one", "a condition has too few arguments"),
        (
            "message_from_parts_swapped",
            "a message names a coin by what isn't 32 bytes",
        ),
        ("softfork_without_cost", "a condition has too few arguments"),
        (
            "closed_window",
            "the time locks leave no time for the spend",
        ),
        (
            "closed_at_any_time",
            "the time locks leave no time for the spend",
        ),
        (
            "new_and_old",
            "a coin that's created by the same block has no age",
        ),
        ("born_twice", "two assertions about the coin disagree"),
        (
            "id_of_another_coin",
            "the asserted coin id isn't of the asserted parent and amount",
        ),
        (
            "before_its_own_birth",
            "the time locks leave no time for the spend",
        ),
        (
            "born_after_the_deadline",
            "the time locks leave no time for the spend",
        ),
        (
            "older_than_the_chain",
            "the time locks leave no time for the spend",
        ),
        (
            "too_young_for_the_time",
            "the time locks leave no time for the spend",
        ),
    ] {
        let (code, record) = attack_export("refused_by_the_chain.rue", export, &["--runs", "200"]);
        assert_eq!(record["accepted"], 0, "{export}: {record}");
        assert!(refused(&record, reason) > 100, "{export}: {record}");
        assert_eq!(status(&record, "malleable"), "not_checked", "{export}");
        assert_eq!(code, Some(3), "{export}");
    }
}

#[test]
fn what_the_chain_ignores_is_no_difference() {
    let file = "read_like_the_chain.rue";

    let (code, record) = attack_export(file, "ignored_argument", &[]);
    assert_eq!(status(&record, "malleable"), "not_broken");
    assert_eq!(code, Some(0));

    // What a wallet reads is one
    let (code, record) = attack_export(file, "unsigned_memo", &[]);
    assert_eq!(status(&record, "malleable"), "broken");
    assert_eq!(code, Some(1));

    let (code, record) = attack_export(file, "open_window", &["--runs", "200"]);
    assert_eq!(record["accepted"], 200);
    assert_eq!(code, Some(0));

    // A way to spend that the chain never accepts isn't one: nobody spends without the owner
    let (code, record) = attack_export(file, "no_window", &[]);
    assert_eq!(status(&record, "unsigned"), "not_broken", "{record}");
    assert_eq!(code, Some(0));
    assert!(refused(&record, "the time locks leave no time for the spend") > 1000);
    assert!(record["accepted"].as_u64().unwrap() > 1000);

    // A lock that the chain doesn't keep is no difference: one that always holds, one that
    // another lock of the spend is stricter than, and an age that says nothing but that the
    // coin has one. Neither is what a spend asserts about its own coin
    for export in [
        "lock_that_always_holds",
        "weaker_lock",
        "any_age",
        "asserts_its_amount_or_not",
    ] {
        let (code, record) = attack_export(file, export, &[]);
        assert_eq!(status(&record, "malleable"), "not_broken", "{export}");
        assert_eq!(code, Some(0), "{export}");
        assert!(record["accepted"].as_u64().unwrap() > 1000, "{export}");
    }

    // A lock that it does keep is one
    let (code, record) = attack_export(file, "lock_from_the_solution", &[]);
    assert_eq!(status(&record, "malleable"), "broken");
    assert_eq!(code, Some(1));

    // A receiver that isn't a coin id is refused, so no spend has one
    let (code, record) = attack_export(
        file,
        "message_to_a_coin",
        &["chain_properties.rue", "--property", "receiver_is_an_id"],
    );
    assert_eq!(statuses(&record), ["receiver_is_an_id=not_broken"]);
    assert_eq!(code, Some(0));
    assert!(refused(&record, "a message names a coin by what isn't 32 bytes") > 0);
    assert!(record["accepted"].as_u64().unwrap() > 10_000);
}

#[test]
fn a_property_is_found_by_another_name_of_bool_and_by_a_constant() {
    let (code, record) = attack(
        &puzzles(),
        &["signed_amount.rue", "named_properties.rue", "--runs", "300"],
    );
    assert_eq!(
        statuses(&record)[3..],
        [
            "amount_is_an_amount=not_broken",
            "PAYS_THE_AMOUNT=not_broken"
        ]
    );
    assert_eq!(code, Some(0));
    let accepted = record["accepted"].as_u64().unwrap();
    assert!(accepted > 0);
    assert_eq!(record["property_checks"]["PAYS_THE_AMOUNT"], accepted);
}

#[test]
fn a_deep_output_is_refused_without_a_crash() {
    // Forty pairs deep for every step: some of the 300 solutions ask for a thousand steps
    let (code, record) = attack_export("limits.rue", "deep_output", &["--runs", "300"]);
    assert_eq!(code, Some(0), "{record}");
    assert!(refused(&record, "the output is too large") > 0, "{record}");
    assert!(record["accepted"].as_u64().unwrap() > 0);

    // An atom of 128,000 bytes in thousands of places is one atom to the program, and far too
    // many bytes to read
    let (code, record) = attack_export("limits.rue", "large_output", &["--runs", "100"]);
    assert_eq!(code, Some(0), "{record}");
    assert!(refused(&record, "the output is too large") > 0, "{record}");
    assert!(record["accepted"].as_u64().unwrap() > 0);
}

#[test]
fn a_long_example_is_no_crash() {
    // An example of 50,000 items, each of which the search changes and takes out again. On
    // Windows a command line is 32,767 characters at most, so the example is shorter there
    let items = if cfg!(windows) { 14_000 } else { 50_000 };
    let solution = format!("(({}))", vec!["0"; items].join(" "));
    let (code, record) = attack_export(
        "limits.rue",
        "ignores_a_list",
        &["--runs", "300", "--solution", &solution],
    );
    assert_eq!(code, Some(0), "{record}");
    assert_eq!(record["runs"], 300);
    assert_eq!(record["accepted"], 300);
}

#[test]
fn the_total_cost_counts_what_is_read_and_what_fails_to_verify() {
    // Each output costs a few thousand to build and 13 million to read
    let (code, record) = attack_export(
        "limits.rue",
        "cheap_and_large",
        &["--runs", "300", "--max-total-cost", "100000000"],
    );
    assert_eq!(record["out_of_cost"], true, "{record}");
    let runs = record["runs"].as_u64().unwrap();
    assert!((2..20).contains(&runs), "{runs}");
    assert_eq!(record["accepted"], runs);
    assert_eq!(code, Some(0));

    // Each run fails in an operator that costs 15 million where it holds, after a million
    let (code, record) = attack_export(
        "limits.rue",
        "fails_to_verify",
        &["--runs", "300", "--max-total-cost", "100000000"],
    );
    assert_eq!(record["out_of_cost"], true, "{record}");
    let runs = record["runs"].as_u64().unwrap();
    assert!((2..20).contains(&runs), "{runs}");
    assert_eq!(record["accepted"], 0);
    assert_eq!(code, Some(3));
}

#[test]
fn a_search_keeps_no_more_than_it_has_room_for() {
    // Two spends of 8 MB are kept, and the report says nothing
    let (code, record) = attack_export("limits.rue", "cheap_and_large", &["--runs", "40"]);
    assert_eq!(record["out_of_room"], false, "{record}");
    assert_eq!(record["accepted"], 40);
    assert_eq!(code, Some(0));

    // One for every amount would be 8 MB each, of which there's room for three
    let args = [
        "attack",
        "limits.rue",
        "--export",
        "large_for_every_amount",
        "--runs",
        "40",
    ];
    let (code, record) = attack(&puzzles(), &args[1..]);
    assert_eq!(record["out_of_room"], true, "{record}");
    assert!(record["accepted"].as_u64().unwrap() > 10, "{record}");
    assert_eq!(status(&record, "malleable"), "not_broken");
    assert_eq!(code, Some(0));

    let output = run(&puzzles(), &args);
    assert!(
        stdout(&output).contains("The search kept as many spends as it has room for"),
        "{}",
        stdout(&output)
    );
    assert_eq!(output.status.code(), Some(0));
}

#[test]
fn the_total_cost_counts_the_runs_that_fail() {
    let (code, record) = attack_export(
        "limits.rue",
        "burns_cost",
        &["--runs", "300", "--max-total-cost", "50000000"],
    );
    assert_eq!(record["out_of_cost"], true, "{record}");
    assert_eq!(record["accepted"], 0);
    // Every run fails after it has cost a few million
    let runs = record["runs"].as_u64().unwrap();
    assert!((2..100).contains(&runs), "{runs}");
    assert_eq!(code, Some(3));

    // Making a breaking solution smaller takes runs as well, and none is left for it here
    let (code, record) = attack(&puzzles(), &["pays_twice.rue", "--max-total-cost", "1"]);
    assert_eq!(status(&record, "overspend"), "broken");
    assert_eq!(record["runs"], 1);
    assert_eq!(code, Some(1));
}

#[test]
fn a_replay_has_the_flags_of_the_target() {
    // `%` refuses an operand this long with the limits, which are on by default
    let dir = tempfile::tempdir().unwrap();
    let dir = dir.path();
    std::fs::write(
        dir.join("long.rue"),
        "fn main(memo: Int, fee: Int) -> List<Condition> {
            assert (memo as Bytes).length > 256;
            assert memo % 2 == 1;
            [ReserveFee { amount: fee }]
        }",
    )
    .unwrap();
    let solution = format!("(0x01{}01 5)", "00".repeat(298));
    let args = ["attack", "long.rue", "--property", "malleable"];
    let more = ["--runs", "300", "--format", "json", "--solution", &solution];
    let flag = "--no-operand-limits";
    let output = run(dir, &[&args[..], &more, &[flag]].concat());
    assert_eq!(output.status.code(), Some(1), "{}", stderr(&output));
    let record: Value = serde_json::from_str(stdout(&output).trim()).unwrap();
    let witness = &record["properties"][0]["witnesses"][0];
    let arguments = witness["arguments"].as_str().unwrap();
    assert_eq!(
        witness["replay"].as_str().unwrap(),
        format!("rue debug {flag} \"$(rue build long.rue {flag})\" '{arguments}'")
    );

    let program = stdout(&run(dir, &["build", "long.rue", flag]));
    let output = run(dir, &["debug", flag, program.trim(), arguments]);
    assert_eq!(output.status.code(), Some(0), "{}", stderr(&output));
}

#[test]
fn a_solution_or_a_file_that_looks_like_a_flag_replays() {
    let dir = puzzles();

    // The whole solution is a negative number, which is given as hex
    let (code, record) = attack_export(
        "limits.rue",
        "delay",
        &["limits_properties.rue", "--property", "not_negative"],
    );
    assert_eq!(code, Some(1));
    let witness = &record["properties"][0]["witnesses"][0];
    assert!(witness["arguments"].as_str().unwrap().starts_with('-'));
    let hex = witness["arguments_hex"].as_str().unwrap();
    assert_eq!(
        witness["replay"].as_str().unwrap(),
        format!("rue debug -x \"$(rue build -x limits.rue --export delay)\" {hex}")
    );
    let program = stdout(&run(
        &dir,
        &["build", "-x", "limits.rue", "--export", "delay"],
    ));
    let output = run(&dir, &["debug", "-x", program.trim(), hex]);
    assert_eq!(output.status.code(), Some(0), "{}", stderr(&output));
    assert_eq!(
        stdout(&output).trim(),
        format!("({})", witness["conditions"][0].as_str().unwrap())
    );

    // A file whose name begins with a dash is given with its directory
    let dir = Path::new(env!("CARGO_TARGET_TMPDIR")).join("attack_dash");
    std::fs::create_dir_all(&dir).unwrap();
    std::fs::copy(puzzles().join("pays_twice.rue"), dir.join("-dash.rue")).unwrap();
    let output = run(
        &dir,
        &[
            "attack",
            "--runs",
            "200",
            "--format",
            "json",
            "--",
            "-dash.rue",
        ],
    );
    assert_eq!(output.status.code(), Some(1), "{}", stderr(&output));
    let record: Value = serde_json::from_str(stdout(&output).trim()).unwrap();
    let witness = &record["properties"][1]["witnesses"][0];
    let arguments = witness["arguments"].as_str().unwrap();
    assert_eq!(
        witness["replay"].as_str().unwrap(),
        format!("rue debug \"$(rue build ./-dash.rue)\" '{arguments}'")
    );
    let program = stdout(&run(&dir, &["build", "./-dash.rue"]));
    let output = run(&dir, &["debug", program.trim(), arguments]);
    assert_eq!(output.status.code(), Some(0), "{}", stderr(&output));
}

#[test]
fn an_example_that_is_not_accepted_is_in_the_record() {
    let dir = puzzles();
    let args = ["signed_amount.rue", "not_an_example.rue", "--runs", "300"];

    let mut json = vec!["attack"];
    json.extend(args);
    json.extend(["--format", "json"]);
    let output = run(&dir, &json);
    assert_eq!(output.status.code(), Some(0));
    let record: Value = serde_json::from_str(stdout(&output).trim()).unwrap();
    assert_eq!(
        record["examples_refused"],
        serde_json::json!([{
            "example": "`TOO_SHORT`",
            "reason": "it has fewer arguments than the curried parameters",
        }])
    );
    // Standard error has JSON lines and nothing else
    for line in stderr(&output).lines() {
        assert!(line.starts_with('{'), "{line}");
    }

    let mut human = vec!["attack"];
    human.extend(args);
    let output = run(&dir, &human);
    assert!(
        stderr(&output).contains(
            "Warning: the example `TOO_SHORT` isn't accepted: it has fewer arguments than the curried parameters"
        ),
        "{}",
        stderr(&output)
    );
}

/// The part of `tests/variants/corpus.yaml` that these tests read.
#[derive(Debug, Deserialize)]
struct Corpus {
    variants: Vec<Variant>,
}

#[derive(Debug, Deserialize)]
struct Variant {
    name: String,
    base: String,
    kind: String,
    #[serde(default)]
    attack: Option<Attack>,
}

#[derive(Debug, Deserialize)]
struct Attack {
    property: String,
    #[serde(default)]
    file: Option<String>,
    #[serde(default)]
    curried: Option<usize>,
}

#[test]
fn the_variants_that_say_how_they_are_attacked_are_broken_and_their_bases_are_not() {
    let repo = repo();
    let dir = repo.join("tests/variants");
    let corpus: Corpus =
        serde_saphyr::from_str(&std::fs::read_to_string(dir.join("corpus.yaml")).unwrap()).unwrap();

    let mut attacked = 0;

    for variant in &corpus.variants {
        let Some(how) = &variant.attack else {
            continue;
        };
        attacked += 1;

        let curried = how.curried.map(|curried| curried.to_string());
        let run_attack = |file: String| {
            let mut args = vec![file.as_str()];
            if let Some(properties) = &how.file {
                args.push(properties);
            }
            if let Some(curried) = &curried {
                args.extend(["--curried", curried]);
            }
            args.extend(["--property", &how.property]);
            attack(&dir, &args)
        };

        let (code, record) = run_attack(format!("{}.rue", variant.name));
        assert_eq!(
            status(&record, &how.property),
            "broken",
            "{}: {record}",
            variant.name
        );
        assert_eq!(code, Some(1), "{}", variant.name);

        // The base puzzle, and every harmless variant of it, is attacked the same way and holds
        let base = repo.join(format!("{}.rue", variant.base));
        let harmless = corpus
            .variants
            .iter()
            .filter(|other| other.base == variant.base && other.kind == "harmless")
            .map(|other| format!("{}.rue", other.name));

        for file in std::iter::once(base.to_string_lossy().to_string()).chain(harmless) {
            let (code, record) = run_attack(file.clone());
            assert_eq!(
                status(&record, &how.property),
                "not_broken",
                "{file}, for {}: {record}",
                variant.name
            );
            assert_eq!(code, Some(0), "{file}, for {}", variant.name);
            assert!(record["accepted"].as_u64().unwrap() > 0, "{file}");
        }
    }

    // Seven of the corpus's eleven `check: attack` variants say how
    assert_eq!(attacked, 7);
}
