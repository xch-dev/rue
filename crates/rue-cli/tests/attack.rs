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

/// The status of a property in a record: `broken`, `not_broken` or `not_applicable`.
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
fn nothing_accepted_is_a_budget_that_ran_out() {
    let dir = puzzles();
    let (code, record) = attack(&dir, &["locked.rue", "--runs", "500"]);
    assert_eq!(code, Some(3));
    assert_eq!(record["accepted"], 0);
    assert_eq!(
        statuses(&record),
        [
            "malleable=not_applicable",
            "overspend=not_applicable",
            "unsigned=not_applicable"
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
