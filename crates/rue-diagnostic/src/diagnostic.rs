use std::{fmt::Write, path::Path};

use crate::{DiagnosticKind, DiagnosticSeverity, LineCol, Lint, Note, SrcLoc, Suggestion};

#[derive(Debug, Clone)]
pub struct Diagnostic {
    pub srcloc: SrcLoc,
    pub kind: DiagnosticKind,
    /// The severity this diagnostic is reported with. For lints, this comes from the configured
    /// lint level rather than from the kind of diagnostic.
    pub severity: DiagnosticSeverity,
    pub notes: Vec<Note>,
    pub suggestions: Vec<Suggestion>,
    /// Names that a misspelled name in this diagnostic might have meant, such as the fields of a
    /// type for an unknown field, shown as a "did you mean" note and as `candidates` in JSON.
    pub candidates: Vec<String>,
}

impl Diagnostic {
    pub fn new(srcloc: SrcLoc, kind: DiagnosticKind, severity: DiagnosticSeverity) -> Self {
        Self {
            srcloc,
            kind,
            severity,
            notes: Vec::new(),
            suggestions: Vec::new(),
            candidates: Vec::new(),
        }
    }

    /// The lint this diagnostic belongs to, if any.
    pub fn lint(&self) -> Option<Lint> {
        self.kind.lint()
    }

    pub fn start(&self) -> LineCol {
        self.srcloc.start()
    }

    pub fn end(&self) -> LineCol {
        self.srcloc.end()
    }

    /// The "did you mean" line for the candidates, if there are any, such as
    /// `did you mean one of `amount`, `amour`?`.
    pub fn candidates_note(&self) -> Option<String> {
        if self.candidates.is_empty() {
            return None;
        }

        let list = self
            .candidates
            .iter()
            .map(|candidate| format!("`{candidate}`"))
            .collect::<Vec<_>>()
            .join(", ");

        Some(if self.candidates.len() == 1 {
            format!("did you mean {list}?")
        } else {
            format!("did you mean one of {list}?")
        })
    }

    /// The message, followed by a line for each note and suggestion, such as
    /// `note: Any code after this is never evaluated at main.rue:2:5`.
    pub fn full_message(&self, relative_to: &Path) -> String {
        let mut message = self.message(relative_to);

        if let Some(candidates) = self.candidates_note() {
            message.push_str("\n  note: ");
            message.push_str(&candidates);
        }

        for note in &self.notes {
            message.push_str("\n  note: ");
            message.push_str(&note.message);

            if let Some(srcloc) = &note.srcloc {
                write!(
                    message,
                    " at {}:{}",
                    srcloc.source.kind.display(relative_to),
                    srcloc.start()
                )
                .unwrap();
            }
        }

        for suggestion in &self.suggestions {
            message.push_str("\n  help: ");
            message.push_str(&suggestion.message);
        }

        message
    }

    pub fn message(&self, relative_to: &Path) -> String {
        let start = self.start();

        format!(
            "{} at {}:{}",
            self.kind,
            self.srcloc.source.kind.display(relative_to),
            start
        )
    }
}
