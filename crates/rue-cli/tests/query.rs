//! The editor's answers as commands (`rue info`, `rue type`, `rue eval`, `rue doc`), which come
//! from the same code as the language server's hover and go-to-definition: each has a snapshot
//! test for the human output and the `--format json` record, plus the exit codes (0 accepted,
//! 1 refused by compile errors, 2 wrong call) and the candidates for an unknown name.

use std::{
    fs,
    path::Path,
    process::{Command, Output},
};

use expect_test::expect;

const RUE: &str = env!("CARGO_BIN_EXE_rue");

const SOURCE: &str = "/// The price of a thing.\nconst PRICE: Int = 42;\n\nconst HASH: Bytes32 = sha256(\"price\");\n\nfn add(a: Int, b: Int) -> Int {\n    a + b\n}\n\nfn main() -> Int {\n    add(PRICE, 1)\n}\n";

fn run(dir: &Path, args: &[&str]) -> Output {
    Command::new(RUE)
        .args(args)
        .current_dir(dir)
        .output()
        .unwrap()
}

fn code(output: &Output) -> i32 {
    output.status.code().unwrap()
}

fn stdout(output: &Output) -> String {
    String::from_utf8_lossy(&output.stdout).to_string()
}

fn stderr(output: &Output) -> String {
    String::from_utf8_lossy(&output.stderr).to_string()
}

fn write_project(dir: &Path, source: &str) {
    fs::create_dir_all(dir.join("puzzles")).unwrap();
    fs::write(
        dir.join("Rue.toml"),
        "[compiler]\nentrypoint = \"puzzles\"\n",
    )
    .unwrap();
    fs::write(dir.join("puzzles/main.rue"), source).unwrap();
}

/// Each line of stderr parses as one JSON record.
fn json_lines(output: &Output) -> Vec<serde_json::Value> {
    stderr(output)
        .lines()
        .map(|line| serde_json::from_str(line).unwrap_or_else(|error| panic!("{error}: {line}")))
        .collect()
}

/// Runs `args` in a project with [`SOURCE`], returning (exit code, stdout).
fn query(args: &[&str]) -> (i32, String) {
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), SOURCE);
    let output = run(dir.path(), args);
    (code(&output), stdout(&output))
}

#[test]
fn info_at_a_reference_shows_the_item_and_its_definition() {
    let (code, out) = query(&["info", "puzzles/main.rue:11:6"]);
    assert_eq!(code, 0);
    expect![[r#"
        fn add(a: Int, b: Int) -> Int
        defined at:
          main.rue:6:4-6:7
    "#]]
    .assert_eq(&out);
}

#[test]
fn info_at_a_declaration_shows_its_documentation_and_references() {
    let (code, out) = query(&["info", "puzzles/main.rue:2:7"]);
    assert_eq!(code, 0);
    expect![[r#"
        const PRICE: Int
        The price of a thing.
        referenced at:
          main.rue:11:9-11:14
    "#]]
    .assert_eq(&out);
}

/// A puzzle that uses a standard-library condition, for `info` on a stdlib reference.
const CONDITION_SOURCE: &str = "const PRICE: Int = 42;\n\nfn main() -> List<Condition> {\n    [CreateCoin { puzzle_hash: sha256(\"x\"), amount: PRICE }]\n}\n";

#[test]
fn info_on_a_standard_library_reference_points_into_the_std_sources() {
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), CONDITION_SOURCE);

    let output = run(dir.path(), &["info", "puzzles/main.rue:4:6"]);
    assert_eq!(code(&output), 0, "{}", stderr(&output));
    expect![[r#"
        CreateCoin = 51 { puzzle_hash: Bytes32, amount: Int, ...memos: Memos | nil }
        Creates a new coin with this coin as its parent. A spend can't create two coins with the
        same puzzle hash and amount, since they would have the same coin ID.
        defined at:
          std/conditions/types.rue:98:5-98:15
    "#]]
    .assert_eq(&stdout(&output));

    // The JSON record carries the same definition, and a `file` that opens from where the
    // command runs
    let output = run(
        dir.path(),
        &["info", "puzzles/main.rue:4:6", "--format", "json"],
    );
    assert_eq!(code(&output), 0, "{}", stderr(&output));
    let record: serde_json::Value = serde_json::from_str(&stdout(&output)).unwrap();
    assert_eq!(record["file"], "puzzles/main.rue");
    assert_eq!(record["definitions"][0]["file"], "std/conditions/types.rue");
    assert_eq!(
        record["definitions"][0]["range"]["start"],
        serde_json::json!([98, 5])
    );
}

#[test]
fn info_json_is_one_record() {
    let (code, out) = query(&["info", "puzzles/main.rue:11:6", "--format", "json"]);
    assert_eq!(code, 0);
    // One line, one JSON object (compared as a Value, so key order doesn't matter)
    assert_eq!(out.lines().count(), 1, "{out}");
    let record: serde_json::Value = serde_json::from_str(&out).unwrap();
    assert_eq!(
        record,
        serde_json::json!({
            "type": "info",
            "file": "puzzles/main.rue",
            "position": { "line": 11, "column": 6 },
            "items": [{ "declaration": "fn add(a: Int, b: Int) -> Int" }],
            "definitions": [
                { "file": "puzzles/main.rue", "range": { "start": [6, 4], "end": [6, 7] } }
            ],
        })
    );
}

#[test]
fn info_rejects_a_bad_position_with_exit_2() {
    for args in [
        vec!["info", "puzzles/main.rue"],
        vec!["info", "puzzles/main.rue:0:1"],
        vec!["info", "puzzles/main.rue:x:1"],
        vec!["info", "puzzles/main.rue:99:1"],
        // A blank line: nothing there, still a wrong call
        vec!["info", "puzzles/main.rue:3:1"],
    ] {
        let dir = tempfile::tempdir().unwrap();
        write_project(dir.path(), SOURCE);
        let output = run(dir.path(), &args);
        assert_eq!(code(&output), 2, "{args:?}: {}", stderr(&output));
        assert!(stderr(&output).contains("Error: "), "{args:?}");
    }
}

#[test]
fn type_prints_the_declaration_of_a_name() {
    let (code, out) = query(&["type", "puzzles/main.rue", "add"]);
    assert_eq!(code, 0);
    expect![[r#"fn add(a: Int, b: Int) -> Int
"#]]
    .assert_eq(&out);

    let (code, out) = query(&["type", "puzzles/main.rue", "HASH", "--format", "json"]);
    assert_eq!(code, 0);
    let record: serde_json::Value = serde_json::from_str(&out).unwrap();
    assert_eq!(record["type"], "type");
    assert_eq!(record["name"], "HASH");
    // JSON paths are relative to where the command runs, so they can be opened
    assert_eq!(record["file"], "puzzles/main.rue");
    assert_eq!(record["items"][0]["declaration"], "const HASH: Bytes32");
    assert_eq!(record["items"][0]["file"], "puzzles/main.rue");
    assert_eq!(record["items"][0]["location"], "main.rue:4:7-4:11");
}

#[test]
fn type_lists_an_exact_name_before_a_variant_with_the_same_short_name() {
    let dir = tempfile::tempdir().unwrap();
    write_project(
        dir.path(),
        "struct Point {\n    x: Int,\n}\n\nenum Kind {\n    Point { y: Int },\n}\n\nfn main() -> Int {\n    1\n}\n",
    );
    let output = run(
        dir.path(),
        &["type", "puzzles/main.rue", "Point", "--format", "json"],
    );
    assert_eq!(code(&output), 0, "{}", stderr(&output));
    let record: serde_json::Value = serde_json::from_str(&stdout(&output)).unwrap();
    // The struct `Point` comes before the variant `Kind::Point`
    assert!(
        record["items"][0]["declaration"]
            .as_str()
            .unwrap()
            .contains("struct Point"),
        "{record}"
    );
}

#[test]
fn type_suggests_candidates_for_an_unknown_name() {
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), SOURCE);
    let output = run(dir.path(), &["type", "puzzles/main.rue", "PRIC"]);
    assert_eq!(code(&output), 2);
    assert!(
        stderr(&output).contains("did you mean `PRICE`?"),
        "{}",
        stderr(&output)
    );
}

#[test]
fn eval_prints_a_constants_value() {
    let (code, out) = query(&["eval", "puzzles/main.rue", "PRICE"]);
    assert_eq!(code, 0);
    expect![[r#"42
"#]]
    .assert_eq(&out);

    // A computed constant is evaluated at compile time, and printed as its bytes
    let (code, out) = query(&["eval", "puzzles/main.rue", "HASH"]);
    assert_eq!(code, 0);
    expect![[
        r#"0x683b531f41ec88a2f345b727afe59757b73162a340a65c86bba62866f8fe556c
"#
    ]]
    .assert_eq(&out);

    let (code, out) = query(&["eval", "puzzles/main.rue", "HASH", "-x"]);
    assert_eq!(code, 0);
    expect![[
        r#"a0683b531f41ec88a2f345b727afe59757b73162a340a65c86bba62866f8fe556c
"#
    ]]
    .assert_eq(&out);

    let (code, out) = query(&["eval", "puzzles/main.rue", "PRICE", "--format", "json"]);
    assert_eq!(code, 0);
    let record: serde_json::Value = serde_json::from_str(&out).unwrap();
    assert_eq!(record["type"], "eval");
    assert_eq!(record["file"], "puzzles/main.rue");
    assert_eq!(record["value"], "42");
    assert_eq!(record["value_type"], "Int");
}

#[test]
fn eval_refuses_a_non_constant_and_suggests_constants() {
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), SOURCE);

    let output = run(dir.path(), &["eval", "puzzles/main.rue", "add"]);
    assert_eq!(code(&output), 2);
    assert!(
        stderr(&output).contains("`add` isn't a constant"),
        "{}",
        stderr(&output)
    );

    let output = run(dir.path(), &["eval", "puzzles/main.rue", "PRIC"]);
    assert_eq!(code(&output), 2);
    assert!(
        stderr(&output).contains("did you mean `PRICE`?"),
        "{}",
        stderr(&output)
    );
}

#[test]
fn doc_prints_a_standard_library_item() {
    let (code, out) = query(&["doc", "tree_hash"]);
    assert_eq!(code, 0);
    expect![[r#"
        # std/tree_hash.rue
        fn tree_hash(value: Any) -> Bytes32
        The tree hash of the value, which is Chia's `sha256tree`: an atom is hashed with
        `tree_hash_atom`, and a pair with `tree_hash_pair` from the tree hashes of its first and rest.
    "#]]
    .assert_eq(&out);
}

#[test]
fn doc_finds_enum_variants_by_their_exported_name() {
    let (code, out) = query(&["doc", "CreateCoin"]);
    assert_eq!(code, 0);
    expect![[r#"
        # std/conditions/types.rue
        CreateCoin = 51 { puzzle_hash: Bytes32, amount: Int, ...memos: Memos | nil }
        Creates a new coin with this coin as its parent. A spend can't create two coins with the
        same puzzle hash and amount, since they would have the same coin ID.
    "#]]
    .assert_eq(&out);
}

#[test]
fn doc_finds_builtins() {
    let (code, out) = query(&["doc", "sha256"]);
    assert_eq!(code, 0);
    assert!(out.contains("fn sha256(value: Bytes) -> Bytes32"), "{out}");
    assert!(out.contains("SHA-256"), "{out}");

    let (code, out) = query(&["doc", "Int", "--format", "json"]);
    assert_eq!(code, 0);
    let record: serde_json::Value = serde_json::from_str(&out).unwrap();
    assert_eq!(record["type"], "doc");
    assert_eq!(record["items"][0]["declaration"], "type Int");
    assert!(
        record["items"][0]["documentation"]
            .as_str()
            .unwrap()
            .contains("signed integer")
    );
}

#[test]
fn doc_suggests_candidates_for_an_unknown_name() {
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), SOURCE);
    let output = run(dir.path(), &["doc", "CreateCoinn"]);
    assert_eq!(code(&output), 2);
    assert!(
        stderr(&output).contains("did you mean `CreateCoin`"),
        "{}",
        stderr(&output)
    );
}

#[test]
fn type_finds_a_function_parameter() {
    let (code, out) = query(&["type", "puzzles/main.rue", "a"]);
    assert_eq!(code, 0);
    expect![[r#"a: Int
"#]]
    .assert_eq(&out);
}

#[test]
fn eval_refuses_an_ambiguous_name_and_lists_each_declaration() {
    let dir = tempfile::tempdir().unwrap();
    write_project(
        dir.path(),
        "const PRICE: Int = 42;\n\nmod inner {\n    export const PRICE: Int = 1;\n}\n\nfn main() -> Int {\n    PRICE\n}\n",
    );
    let output = run(dir.path(), &["eval", "puzzles/main.rue", "PRICE"]);
    assert_eq!(code(&output), 2);
    let err = stderr(&output);
    assert!(err.contains("declared more than once"), "{err}");
    assert!(err.contains("main.rue:1:7"), "{err}");
    assert!(err.contains("main.rue:4:18"), "{err}");
}

#[test]
fn eval_suggests_only_constants_for_an_unknown_name() {
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), SOURCE);

    // A name close to a constant suggests the constant
    let output = run(dir.path(), &["eval", "puzzles/main.rue", "PRIC"]);
    assert_eq!(code(&output), 2);
    assert!(
        stderr(&output).contains("did you mean `PRICE`?"),
        "{}",
        stderr(&output)
    );

    // A name close to the function `add` doesn't suggest it, since `eval` only takes constants
    let output = run(dir.path(), &["eval", "puzzles/main.rue", "addd"]);
    assert_eq!(code(&output), 2);
    let err = stderr(&output);
    assert!(err.contains("no constant named `addd`"), "{err}");
    assert!(!err.contains("`add`"), "{err}");
}

#[test]
fn eval_respects_the_target_flags() {
    let dir = tempfile::tempdir().unwrap();
    write_project(
        dir.path(),
        "const K: Bytes32 = keccak256(\"x\");\n\nfn main() -> Bytes32 {\n    K\n}\n",
    );

    // keccak256 needs hard fork 2, so without the flag the project is refused (exit 1)...
    let output = run(dir.path(), &["eval", "puzzles/main.rue", "K"]);
    assert_eq!(code(&output), 1, "{}", stderr(&output));

    // ...and with it the constant evaluates
    let output = run(
        dir.path(),
        &["eval", "puzzles/main.rue", "K", "--hard-fork-2"],
    );
    assert_eq!(code(&output), 0, "{}", stderr(&output));
    expect![[
        r#"0x7521d1cadbcfa91eec65aa16715b94ffc1c9654ba57ea2ef1a2127bca1127a83
"#
    ]]
    .assert_eq(&stdout(&output));
}

#[test]
fn doc_works_outside_a_project() {
    let dir = tempfile::tempdir().unwrap();
    let output = run(dir.path(), &["doc", "CreateCoin"]);
    assert_eq!(code(&output), 0, "{}", stderr(&output));
    assert!(
        stdout(&output).contains("CreateCoin = 51"),
        "{}",
        stdout(&output)
    );

    // Even with a broken project next to it
    write_project(dir.path(), "fn main() -> Int {\n    broken\n}\n");
    let output = run(dir.path(), &["doc", "tree_hash"]);
    assert_eq!(code(&output), 0, "{}", stderr(&output));
    assert!(
        stdout(&output).contains("fn tree_hash"),
        "{}",
        stdout(&output)
    );
}

#[test]
fn doc_suggests_builtin_names() {
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), SOURCE);
    let output = run(dir.path(), &["doc", "sha25"]);
    assert_eq!(code(&output), 2);
    assert!(
        stderr(&output).contains("did you mean `sha256`?"),
        "{}",
        stderr(&output)
    );
}

#[test]
fn wrong_calls_are_json_error_records_in_json_format() {
    let dir = tempfile::tempdir().unwrap();
    write_project(
        dir.path(),
        "const PRICE: Int = 42;\n\nfn main() -> Int {\n    PRICE\n}\n",
    );
    let output = run(
        dir.path(),
        &["eval", "puzzles/main.rue", "NOPE", "--format", "json"],
    );
    assert_eq!(code(&output), 2);
    let records = json_lines(&output);
    let errors: Vec<&serde_json::Value> = records
        .iter()
        .filter(|record| record["type"] == "error")
        .collect();
    assert_eq!(errors.len(), 1, "{}", stderr(&output));
    assert!(errors[0]["message"].as_str().unwrap().contains("NOPE"));
}

#[test]
fn info_json_at_an_unreferenced_declaration_says_references() {
    let dir = tempfile::tempdir().unwrap();
    write_project(
        dir.path(),
        "const UNUSED: Int = 3;\n\nfn main() -> Int {\n    1\n}\n",
    );

    let output = run(
        dir.path(),
        &["info", "puzzles/main.rue:1:7", "--format", "json"],
    );
    assert_eq!(code(&output), 0, "{}", stderr(&output));
    let record: serde_json::Value = serde_json::from_str(&stdout(&output)).unwrap();
    assert_eq!(record["references"], serde_json::json!([]));
    assert!(record.get("definitions").is_none(), "{record}");

    let output = run(dir.path(), &["info", "puzzles/main.rue:1:7"]);
    assert_eq!(code(&output), 0, "{}", stderr(&output));
    expect![[r#"
        const UNUSED: Int
        no references
    "#]]
    .assert_eq(&stdout(&output));
}

#[test]
fn doc_documents_a_module_with_its_exports() {
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), SOURCE);

    let output = run(dir.path(), &["doc", "utils"]);
    assert_eq!(code(&output), 0, "{}", stderr(&output));
    let out = stdout(&output);
    assert!(out.contains("mod utils"), "{out}");
    assert!(out.contains("Exports: `deep_equal`"), "{out}");

    let output = run(dir.path(), &["doc", "utils", "--format", "json"]);
    assert_eq!(code(&output), 0, "{}", stderr(&output));
    let record: serde_json::Value = serde_json::from_str(&stdout(&output)).unwrap();
    assert_eq!(record["items"][0]["declaration"], "mod utils");
    assert!(
        record["items"][0]["documentation"]
            .as_str()
            .unwrap()
            .contains("deep_equal")
    );
}

#[test]
fn eval_hex_json_is_the_value_not_the_program() {
    let dir = tempfile::tempdir().unwrap();
    write_project(
        dir.path(),
        "const PRICE: Int = 42;\n\nfn main() -> Int {\n    PRICE\n}\n",
    );
    let output = run(
        dir.path(),
        &[
            "eval",
            "puzzles/main.rue",
            "PRICE",
            "-x",
            "--format",
            "json",
        ],
    );
    assert_eq!(code(&output), 0, "{}", stderr(&output));
    let record: serde_json::Value = serde_json::from_str(&stdout(&output)).unwrap();
    // The value 42 serializes to 0x2a; the program that returns it would be ff012a
    assert_eq!(record["value_hex"], "2a", "{record}");
    assert_eq!(record["file"], "puzzles/main.rue");
}

#[test]
fn eval_does_not_answer_from_the_standard_library() {
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), SOURCE);
    let output = run(dir.path(), &["eval", "puzzles/main.rue", "CREATE_COIN"]);
    assert_eq!(code(&output), 2);
    assert!(
        stderr(&output).contains("no constant named"),
        "{}",
        stderr(&output)
    );
}

#[test]
fn eval_can_run_out_of_budget_with_exit_3() {
    let dir = tempfile::tempdir().unwrap();
    write_project(
        dir.path(),
        "const PRICE: Int = 42;\n\nfn main() -> Int {\n    PRICE\n}\n",
    );
    let output = run(
        dir.path(),
        &["eval", "puzzles/main.rue", "PRICE", "--max-cost", "1"],
    );
    assert_eq!(code(&output), 3, "{}", stderr(&output));
}

#[test]
fn type_finds_an_enum_variant_by_its_short_name() {
    let dir = tempfile::tempdir().unwrap();
    write_project(
        dir.path(),
        "enum Kind {\n    A,\n    B,\n}\n\nfn main() -> Kind {\n    Kind::A\n}\n",
    );
    let output = run(dir.path(), &["type", "puzzles/main.rue", "A"]);
    assert_eq!(code(&output), 0, "{}", stderr(&output));
    assert!(stdout(&output).contains("Kind::A"), "{}", stdout(&output));
}

#[test]
fn info_on_a_directory_is_a_clear_wrong_call() {
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), SOURCE);
    let output = run(dir.path(), &["info", "puzzles:1:1"]);
    assert_eq!(code(&output), 2);
    assert!(
        stderr(&output).contains("is a directory"),
        "{}",
        stderr(&output)
    );
}

#[test]
fn all_query_commands_print_json_error_records_in_json_format() {
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), SOURCE);

    for args in [
        vec!["info", "puzzles/main.rue:99:1", "--format", "json"],
        vec!["info", "puzzles/main.rue", "--format", "json"],
        vec!["type", "puzzles/main.rue", "NOPE", "--format", "json"],
        vec!["eval", "puzzles/main.rue", "NOPE", "--format", "json"],
        vec!["doc", "NOPE", "--format", "json"],
    ] {
        let output = run(dir.path(), &args);
        assert_eq!(code(&output), 2, "{args:?}: {}", stderr(&output));
        let errors: Vec<serde_json::Value> = json_lines(&output)
            .into_iter()
            .filter(|record| record["type"] == "error")
            .collect();
        assert_eq!(errors.len(), 1, "{args:?}: {}", stderr(&output));
    }
}

#[test]
fn query_commands_refuse_a_broken_project_with_exit_1() {
    let dir = tempfile::tempdir().unwrap();
    write_project(dir.path(), "fn main() -> Int {\n    undefined_name\n}\n");

    // `doc` doesn't load the project, so a broken one doesn't refuse it (see
    // doc_works_outside_a_project)
    for args in [
        vec!["info", "puzzles/main.rue:1:1"],
        vec!["type", "puzzles/main.rue", "main"],
        vec!["eval", "puzzles/main.rue", "main"],
    ] {
        let output = run(dir.path(), &args);
        assert_eq!(code(&output), 1, "{args:?}: {}", stderr(&output));
        // The human format doesn't print codes; the JSON one does
        assert!(stderr(&output).contains("Undeclared symbol"), "{args:?}");

        let mut json_args = args.clone();
        json_args.extend(["--format", "json"]);
        let output = run(dir.path(), &json_args);
        assert_eq!(code(&output), 1, "{json_args:?}: {}", stderr(&output));
        assert!(stderr(&output).contains("E0032"), "{json_args:?}");
    }
}
