//! Diagnostics as JSON, which `rue build --format json` and `rue test --format json` print as one
//! object per line, so that agents and other tools can read them without parsing the human format.

use std::path::Path;

use serde::Serialize;

use crate::{Diagnostic, DiagnosticKind, DiagnosticSeverity, LineCol, SrcLoc};

/// A diagnostic as a JSON object. Line and column numbers are from 1, and columns count characters,
/// the same as the human format prints them.
#[derive(Debug, Clone, Serialize)]
pub struct JsonDiagnostic {
    /// Always `"diagnostic"`, so a consumer can tell records apart from `test_failure` and
    /// `debug` records and CLI errors.
    #[serde(rename = "type")]
    pub kind: &'static str,
    /// The stable code of the diagnostic: an `E` code for errors, the lint's name for lints.
    pub code: &'static str,
    pub severity: &'static str,
    /// The file the diagnostic is in, shown relative to the base path. Absent for CLI-level
    /// messages that have no source location, such as a rejected lint flag.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub file: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub range: Option<JsonRange>,
    /// The message, without the location that `file` and `range` give.
    pub message: String,
    /// Names the misspelled name in the message might have meant, such as a type's fields.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub candidates: Vec<String>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub notes: Vec<JsonNote>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub suggestions: Vec<JsonSuggestion>,
}

/// A line and column, as `[line, column]`, both from 1.
pub type JsonPosition = [usize; 2];

/// The range of a diagnostic or edit, as `{"start": [line, column], "end": [line, column]}`.
#[derive(Debug, Clone, Copy, Serialize)]
pub struct JsonRange {
    pub start: JsonPosition,
    pub end: JsonPosition,
}

fn position(line_col: LineCol) -> JsonPosition {
    [line_col.line + 1, line_col.col + 1]
}

fn range(srcloc: &SrcLoc) -> JsonRange {
    JsonRange {
        start: position(srcloc.start()),
        end: position(srcloc.end()),
    }
}

/// A note attached to a diagnostic, which may point at another location.
#[derive(Debug, Clone, Serialize)]
pub struct JsonNote {
    pub message: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub location: Option<JsonLocation>,
}

/// A location a note points at.
#[derive(Debug, Clone, Serialize)]
pub struct JsonLocation {
    pub file: String,
    pub range: JsonRange,
}

/// A suggested fix, whose edits a tool can apply to the source.
#[derive(Debug, Clone, Serialize)]
pub struct JsonSuggestion {
    pub message: String,
    pub applicability: &'static str,
    pub edits: Vec<JsonEdit>,
}

/// A replacement of the text at a range.
#[derive(Debug, Clone, Serialize)]
pub struct JsonEdit {
    /// The file the edit is in, shown like `file` on diagnostics.
    pub file: String,
    pub range: JsonRange,
    /// The text to replace the range with.
    pub text: String,
}

/// A test failure, as a JSON object that `rue test --format json` prints on stderr for each
/// failed test.
#[derive(Debug, Clone, Serialize)]
pub struct JsonTestFailure {
    /// Always `"test_failure"`, so a consumer can tell records apart.
    #[serde(rename = "type")]
    pub kind: &'static str,
    /// The name of the test function.
    pub test: String,
    /// The file the test is in, shown like `file` on diagnostics.
    pub file: String,
    /// Why it failed, such as `raise: "assertion failed at main.rue:6:5"`.
    pub message: String,
    /// Whether it failed because it ran out of cost, rather than getting an answer.
    pub cost_exceeded: bool,
    /// Where it failed in the source, if it raised and a trace could be built.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub trace: Option<String>,
}

impl JsonTestFailure {
    pub fn new(
        test: impl Into<String>,
        file: impl Into<String>,
        message: impl Into<String>,
        cost_exceeded: bool,
    ) -> Self {
        Self {
            kind: "test_failure",
            test: test.into(),
            file: file.into(),
            message: message.into(),
            cost_exceeded,
            trace: None,
        }
    }
}

/// A summary of a `rue test` run, printed once at the end in `--format json`, so that an agent can
/// tell "all tests passed" from "no tests ran" (which also exits 0).
#[derive(Debug, Clone, Copy, Serialize)]
pub struct JsonTestSummary {
    /// Always `"test_summary"`, so a consumer can tell records apart.
    #[serde(rename = "type")]
    pub kind: &'static str,
    /// How many tests ran.
    pub tests: usize,
    /// How many of them failed.
    pub failed: usize,
}

impl JsonTestSummary {
    pub fn new(tests: usize, failed: usize) -> Self {
        Self {
            kind: "test_summary",
            tests,
            failed,
        }
    }
}

/// A `debug` statement's output, as a JSON object that `rue test --format json` prints on stderr
/// instead of the human text.
#[derive(Debug, Clone, Serialize)]
pub struct JsonDebug {
    /// Always `"debug"`.
    #[serde(rename = "type")]
    pub kind: &'static str,
    /// Where in the source the `debug` statement is, such as `main.rue:5:5`.
    pub location: String,
    /// The value that was printed.
    pub value: String,
}

impl JsonDebug {
    pub fn new(location: impl Into<String>, value: impl Into<String>) -> Self {
        Self {
            kind: "debug",
            location: location.into(),
            value: value.into(),
        }
    }
}

/// A CLI-level error, as a JSON object that `--format json` prints on stderr for errors that
/// aren't diagnostics (bad flags, no project, IO errors).
#[derive(Debug, Clone, Serialize)]
pub struct JsonCliError {
    /// Always `"error"`.
    #[serde(rename = "type")]
    pub kind: &'static str,
    pub message: String,
}

impl JsonCliError {
    pub fn new(message: impl Into<String>) -> Self {
        Self {
            kind: "error",
            message: message.into(),
        }
    }
}

impl DiagnosticSeverity {
    /// The name of the severity in the JSON format.
    pub fn name(self) -> &'static str {
        match self {
            Self::Error => "error",
            Self::Warning => "warning",
        }
    }
}

impl Diagnostic {
    /// The stable code of this diagnostic: an `E` code for errors, the lint's name for lints.
    pub fn code(&self) -> &'static str {
        self.kind.code()
    }

    /// This diagnostic as a JSON object, with paths shown relative to `relative_to` like the human
    /// format shows them.
    pub fn to_json(&self, relative_to: &Path) -> JsonDiagnostic {
        JsonDiagnostic::from_diagnostic(self, relative_to)
    }
}

impl JsonDiagnostic {
    /// A diagnostic as a JSON object, with paths shown relative to `relative_to`.
    pub fn from_diagnostic(diagnostic: &Diagnostic, relative_to: &Path) -> Self {
        Self {
            kind: "diagnostic",
            code: diagnostic.code(),
            severity: diagnostic.severity.name(),
            file: Some(diagnostic.srcloc.source.kind.display(relative_to)),
            range: Some(range(&diagnostic.srcloc)),
            message: diagnostic.kind.to_string(),
            candidates: diagnostic.candidates.clone(),
            notes: diagnostic
                .notes
                .iter()
                .map(|note| JsonNote {
                    message: note.message.clone(),
                    location: note.srcloc.as_ref().map(|srcloc| JsonLocation {
                        file: srcloc.source.kind.display(relative_to),
                        range: range(srcloc),
                    }),
                })
                .collect(),
            suggestions: diagnostic
                .suggestions
                .iter()
                .map(|suggestion| JsonSuggestion {
                    message: suggestion.message.clone(),
                    applicability: match suggestion.applicability {
                        crate::Applicability::MachineApplicable => "machine_applicable",
                        crate::Applicability::MaybeIncorrect => "maybe_incorrect",
                    },
                    edits: suggestion
                        .edits
                        .iter()
                        .map(|edit| JsonEdit {
                            file: edit.srcloc.source.kind.display(relative_to),
                            range: range(&edit.srcloc),
                            text: edit.replacement.clone(),
                        })
                        .collect(),
                })
                .collect(),
        }
    }

    /// A CLI-level message as a JSON object, with an optional location.
    pub fn message(
        kind: &DiagnosticKind,
        severity: DiagnosticSeverity,
        srcloc: Option<&SrcLoc>,
        relative_to: &Path,
    ) -> Self {
        Self {
            kind: "diagnostic",
            code: kind.code(),
            severity: severity.name(),
            file: srcloc.map(|srcloc| srcloc.source.kind.display(relative_to)),
            range: srcloc.map(range),
            message: kind.to_string(),
            candidates: Vec::new(),
            notes: Vec::new(),
            suggestions: Vec::new(),
        }
    }
}
