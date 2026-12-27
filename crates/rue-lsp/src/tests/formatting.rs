use expect_test::expect;
use rue_formatter::FormatError;
use tower_lsp_server::ls_types::{Position, Range};

use super::TestProject;
use crate::{REQUEST_FAILED, document_end, formatting_error};

#[test]
fn test_formatting_edits_whole_document() {
    let project = TestProject::new(&[("main.rue", "fn main()->Int{\n42\n}")]);

    let edits = project.formatting("main.rue").unwrap().unwrap();
    assert_eq!(edits.len(), 1);
    assert_eq!(
        edits[0].range,
        Range::new(Position::new(0, 0), Position::new(2, 1))
    );
    expect![[r#"
        fn main() -> Int {
            42
        }
    "#]]
    .assert_eq(&edits[0].new_text);
}

#[test]
fn test_formatting_already_formatted() {
    let project = TestProject::new(&[("main.rue", "fn main() -> Int {\n    42\n}\n")]);

    assert_eq!(project.formatting("main.rue").unwrap(), Some(Vec::new()));
}

#[test]
fn test_formatting_uses_unsaved_contents() {
    let project = TestProject::new(&[("main.rue", "fn main() -> Int {\n    42\n}\n")]);

    project.change("main.rue", Some("fn main()->Int{\n1\n}\n"));

    let edits = project.formatting("main.rue").unwrap().unwrap();
    assert_eq!(edits.len(), 1);
    expect![[r#"
        fn main() -> Int {
            1
        }
    "#]]
    .assert_eq(&edits[0].new_text);
}

#[test]
fn test_formatting_respects_manifest() {
    let project = TestProject::with_manifest(
        Some("[compiler]\nentrypoint = \".\"\nstd = false\n\n[formatter]\nindent_width = 2\n"),
        &[("main.rue", "fn main() -> Int {\n    42\n}\n")],
    );

    let edits = project.formatting("main.rue").unwrap().unwrap();
    assert_eq!(edits.len(), 1);
    expect![[r#"
        fn main() -> Int {
          42
        }
    "#]]
    .assert_eq(&edits[0].new_text);
}

#[test]
fn test_formatting_syntax_error() {
    let project = TestProject::new(&[("main.rue", "fn main() -> Int {\n    42\n")]);

    // It isn't an error, which an editor that formats on save would show each time
    assert_eq!(project.formatting("main.rue").unwrap(), None);

    let project = TestProject::with_manifest(
        Some("[compiler]\nentrypoint = \"src\"\nstd = false\n"),
        &[
            ("src/main.rue", "fn main() -> Int { 42 }"),
            ("scratch.rue", "fn unfinished("),
        ],
    );
    assert_eq!(project.formatting("scratch.rue").unwrap(), None);
}

#[test]
fn test_formatting_failures() {
    // A manifest that can't be read is worth saying, but isn't the fault of the request. Its error
    // goes on with the part of the manifest that it's about
    let project = TestProject::with_manifest(
        Some("[compiler]\nentrypoint = \".\"\n\n[formatter]\nindent_width = \"wide\"\n"),
        &[("main.rue", "fn main() -> Int {\n    42\n}\n")],
    );
    let error = project.formatting("main.rue").unwrap_err();
    assert_eq!(error.code.code(), REQUEST_FAILED);
    assert!(error.message.contains("Rue.toml"), "{}", error.message);
    assert!(error.message.contains("invalid type"), "{}", error.message);
    assert_eq!(error.message.lines().count(), 1, "{}", error.message);

    // Neither is a file that doesn't exist
    let project = TestProject::new(&[("main.rue", "fn main() -> Int {\n    42\n}\n")]);
    let error = project.formatting("missing.rue").unwrap_err();
    assert_eq!(error.code.code(), REQUEST_FAILED);

    // The formatter's own checks can fail with the whole file in the message
    let error = formatting_error(&FormatError::Internal(
        "formatting was not idempotent\nfirst:\nfn main() {}\nsecond:\n".to_string(),
    ))
    .unwrap_err();
    assert_eq!(error.code.code(), REQUEST_FAILED);
    expect!["The file was left as it is, since it can't be formatted safely: formatter invariant failed: formatting was not idempotent"].assert_eq(&error.message);
}

#[test]
fn test_document_end() {
    assert_eq!(document_end(""), Position::new(0, 0));
    assert_eq!(document_end("abc"), Position::new(0, 3));
    assert_eq!(document_end("abc\n"), Position::new(1, 0));
    assert_eq!(document_end("abc\ndef"), Position::new(1, 3));
    assert_eq!(document_end("abc\r\ndef\r\n"), Position::new(2, 0));
    assert_eq!(document_end("abc\r\nde"), Position::new(1, 2));
    // A `\r` on its own ends a line too.
    assert_eq!(document_end("abc\r"), Position::new(1, 0));
    assert_eq!(document_end("abc\rde"), Position::new(1, 2));
    // Characters are counted in UTF-16 code units.
    assert_eq!(document_end("a\n\u{1F600}é"), Position::new(1, 3));
}
