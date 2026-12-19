//! Diagnostics as JSON, which `rue build --format json` and `rue test --format json` print as one
//! object per line, so that agents and other tools can read them without parsing the human format.

use std::path::Path;

use serde::Serialize;

use crate::{Diagnostic, DiagnosticSeverity, LineCol, SrcLoc};

/// A diagnostic as a JSON object. Line and column numbers are from 1, and columns count characters,
/// the same as the human format prints them.
#[derive(Debug, Clone, Serialize)]
pub struct JsonDiagnostic {
    /// The stable code of the diagnostic: an `E` code for errors, the lint's name for lints.
    pub code: &'static str,
    pub severity: &'static str,
    /// The file the diagnostic is in, shown relative to the base path like the human format.
    pub file: String,
    pub range: JsonRange,
    /// The message, without the location that `file` and `range` give.
    pub message: String,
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
    /// Why it failed, such as `raise: "assertion failed at main.rue:6:5"`.
    pub message: String,
    /// Whether it failed because it ran out of cost, rather than getting an answer.
    pub cost_exceeded: bool,
    /// Where it failed in the source, if it raised and a trace could be built.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub trace: Option<String>,
}

impl JsonTestFailure {
    pub fn new(test: impl Into<String>, message: impl Into<String>, cost_exceeded: bool) -> Self {
        Self {
            kind: "test_failure",
            test: test.into(),
            message: message.into(),
            cost_exceeded,
            trace: None,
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
        JsonDiagnostic {
            code: self.code(),
            severity: self.severity.name(),
            file: self.srcloc.source.kind.display(relative_to),
            range: range(&self.srcloc),
            message: self.kind.to_string(),
            notes: self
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
            suggestions: self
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
}
