use std::{fmt::Write, path::Path};

use crate::{DiagnosticKind, DiagnosticSeverity, LineCol, Lint, Note, SrcLoc, Suggestion};

/// How the type of something that couldn't be compiled is written.
pub const UNRESOLVED: &str = "{unresolved}";

#[derive(Debug, Clone)]
pub struct Diagnostic {
    pub srcloc: SrcLoc,
    pub kind: DiagnosticKind,
    /// The severity this diagnostic is reported with. For lints, this comes from the configured
    /// lint level rather than from the kind of diagnostic.
    pub severity: DiagnosticSeverity,
    pub notes: Vec<Note>,
    pub suggestions: Vec<Suggestion>,
}

impl Diagnostic {
    pub fn new(srcloc: SrcLoc, kind: DiagnosticKind, severity: DiagnosticSeverity) -> Self {
        Self {
            srcloc,
            kind,
            severity,
            notes: Vec::new(),
            suggestions: Vec::new(),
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

    /// The message, followed by a line for each note and suggestion, such as
    /// `note: Any code after this is never evaluated at main.rue:2:5`.
    pub fn full_message(&self, relative_to: &Path) -> String {
        let mut message = self.message(relative_to);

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

    /// What the diagnostic says, without where it is. The type of a hole is written as `?`, like
    /// the hole itself, where the kind has [`UNRESOLVED`]. A string in a type is written in
    /// quotes, and is left as it is.
    pub fn text(&self) -> String {
        let message = self.kind.to_string();
        let mut text = String::with_capacity(message.len());
        let mut in_string = false;
        let mut rest = message.as_str();

        while let Some(char) = rest.chars().next() {
            if !in_string && let Some(after) = rest.strip_prefix(UNRESOLVED) {
                text.push('?');
                rest = after;
                continue;
            }

            // The character after a backslash in a string doesn't end it
            let count = if in_string && char == '\\' { 2 } else { 1 };
            let end = rest
                .char_indices()
                .nth(count)
                .map_or(rest.len(), |(index, _)| index);

            if char == '"' {
                in_string = !in_string;
            }

            text.push_str(&rest[..end]);
            rest = &rest[end..];
        }

        text
    }

    /// Whether it shows a type with a part that couldn't be compiled, or that's a hole.
    pub fn shows_unresolved(&self) -> bool {
        self.text() != self.kind.to_string()
    }

    pub fn message(&self, relative_to: &Path) -> String {
        let start = self.start();

        format!(
            "{} at {}:{}",
            self.text(),
            self.srcloc.source.kind.display(relative_to),
            start
        )
    }
}
