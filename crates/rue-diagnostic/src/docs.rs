//! Generated documentation for the agent skill (`skills/rue/references/`), so that the skill's
//! error and lint tables and `rue explain <code>` all come from the same source as the codes:
//! [`DiagnosticKind::ALL`] for the codes and variants, the `#[error("...")]` attributes in
//! `kind.rs` for the message templates, and [`Lint::ALL`]/[`LintGroup::ALL`] for the lints.
//! The pin tests at the bottom regenerate the files and compare them, so a change to any of
//! those fails the tests until the docs are regenerated (`BLESS=1 cargo test -p rue-diagnostic`).

use std::{fmt::Write as _, sync::OnceLock};

use crate::{DiagnosticKind, Lint, LintGroup};

/// What a diagnostic kind means and what to write instead, for the kinds agents hit most: the
/// cause of the error, and the fix. `None` for the rest, which the table marks with an em dash.
pub fn explain(kind: &DiagnosticKind) -> Option<(&'static str, &'static str)> {
    let (cause, write) = match kind {
        DiagnosticKind::UnknownToken(_) => (
            "A character the lexer doesn't know",
            "Remove it, or check for a stray unicode character",
        ),
        DiagnosticKind::UnexpectedToken(_, _) => (
            "Syntax that doesn't fit here",
            "The message lists what was expected; fix the syntax by hand (`rue fmt` skips files with syntax errors)",
        ),
        DiagnosticKind::UnterminatedString => {
            ("A string literal that never ends", "Close it with a quote")
        }
        DiagnosticKind::UnterminatedHex => (
            "A hex literal `0x` with no digits after it",
            "Write at least one hex digit after `0x`, e.g. `0xab`",
        ),
        DiagnosticKind::UnterminatedBinary => (
            "A binary literal `0b` with no digits after it",
            "Write at least one binary digit after `0b`, e.g. `0b101`",
        ),
        DiagnosticKind::UnterminatedOctal => (
            "An octal literal `0o` with no digits after it",
            "Write at least one octal digit after `0o`, e.g. `0o17`",
        ),
        DiagnosticKind::DuplicateSymbol(_) | DiagnosticKind::DuplicateType(_) => (
            "Two items with the same name in one scope",
            "Rename one of them",
        ),
        DiagnosticKind::UndeclaredSymbol(_) => (
            "The name isn't declared or imported where it's used",
            "Check the spelling against the `candidates` the diagnostic lists, declare it, or `import` it",
        ),
        DiagnosticKind::UndeclaredType(_) => (
            "The type name isn't declared or imported where it's used",
            "Check the spelling against the `candidates`, declare the type, or `import` it",
        ),
        DiagnosticKind::DuplicateField(_) => (
            "The same struct field is written twice in a struct declaration or initializer",
            "Remove the duplicate",
        ),
        DiagnosticKind::IncompatibleType(_, _) => (
            "The types have no values in common, so no cast exists between them",
            "Change the value or the declared type",
        ),
        DiagnosticKind::UnassignableType(_, _) => (
            "The types are semantically different, so assigning needs an explicit cast",
            "Convert the value with `as`",
        ),
        DiagnosticKind::UnguardedAssignment(_, _) | DiagnosticKind::UnguardedCast(_, _) => (
            "The value's type is only valid under a type guard, and there is none here",
            "Guard the value first (`if x is T { ... }` or `match`), or `assert` it",
        ),
        DiagnosticKind::IncompatibleCast(_, _) => (
            "The cast changes the runtime representation",
            "Use `unchecked_cast` only if you're sure the bits mean the same thing",
        ),
        DiagnosticKind::UninhabitedCast(_, _) => (
            "The target type has no values",
            "Cast to a type that has values",
        ),
        DiagnosticKind::IncompatibleGuard(_, _) => (
            "The guard's type and the value's type have no values in common",
            "Guard with a type the value can actually have",
        ),
        DiagnosticKind::NonExhaustiveMatch(_, _) => (
            "A `match` doesn't handle every possible value",
            "Add an arm for the missing cases the message lists",
        ),
        DiagnosticKind::MissingElse => (
            "An `if` expression without an `else` branch, which needs one to have a value",
            "Add `else { ... }`, or make the `if` a statement",
        ),
        DiagnosticKind::MissingReturn => (
            "A function can reach its end without returning a value",
            "Return or `raise` on every path, or end in an expression",
        ),
        DiagnosticKind::IncompatibleBinaryOp(_, _, _)
        | DiagnosticKind::IncompatibleUnaryOp(_, _) => (
            "The operator doesn't exist for these operand types",
            "Cast the operands, or use an operator that exists for them",
        ),
        DiagnosticKind::MissingLetValue => (
            "A `let` without a value, which can't be reassigned later",
            "Give it a value",
        ),
        DiagnosticKind::UnknownField(_, _) => (
            "The type has no field with that name",
            "Use one of the fields the `candidates` list, or declare the field",
        ),
        DiagnosticKind::SubpathNotSupported(_) => (
            "A `::` path continues after a name that isn't a module (enum variant paths like `E::A` are fine)",
            "Use the item directly, or import it from a module",
        ),
        DiagnosticKind::PrivateSymbol(_, _) | DiagnosticKind::PrivateType(_, _) => (
            "The item isn't exported from its module",
            "Add `export` to its declaration, or import it from where it's visible",
        ),
        DiagnosticKind::CannotReferenceModule(_) => (
            "A module is used where a value or type is expected",
            "Import the item you want from it instead",
        ),
        DiagnosticKind::ExpectedSymbol(_) => (
            "The name is a type or module, where a value was expected",
            "Use the value with the same name, or qualify it",
        ),
        DiagnosticKind::ExpectedType(_) => (
            "The name is a value or module, where a type was expected",
            "Use the type with the same name, or qualify it",
        ),
        DiagnosticKind::NonStructInitializer(_) => (
            "A struct initializer is written for a non-struct type",
            "Initialize the value the type actually has",
        ),
        DiagnosticKind::MissingRequiredFields(_, _) => (
            "A struct initializer doesn't set every field without a default",
            "Set the fields the message lists",
        ),
        DiagnosticKind::InvalidFunctionCall(_) => ("The value isn't a function", "Call a function"),
        DiagnosticKind::CannotInferParameterType => (
            "A lambda's parameter type can't be inferred from its uses",
            "Annotate the parameter's type",
        ),
        DiagnosticKind::MissingSpread => (
            "A spread parameter (`...solution`) is called without `...`",
            "Call it with a spread: `main(...[1, 2])`",
        ),
        DiagnosticKind::ExpectedArguments(_, _) => (
            "A function is called with the wrong number of arguments",
            "Pass the number the message says",
        ),
        DiagnosticKind::NonFinalSpread(_) => (
            "A `...` spread isn't the last item, so the items after it would be lost",
            "Move the spread last",
        ),
        DiagnosticKind::MissingField(_, _) => (
            "The field exists on the struct, but its underlying type doesn't have it (bindings, field access and struct spreads all report this)",
            "Use a field the underlying type has, or remove it",
        ),
        DiagnosticKind::CannotIndexPair(_) => (
            "Only bytes can be indexed or sliced; pairs are walked with `.first` and `.rest`",
            "Destructure the pair, or index bytes",
        ),
        DiagnosticKind::UnresolvedImport(_) => (
            "The imported name isn't exported by the module in the path",
            "Use one of the `candidates` the diagnostic lists, or check the path",
        ),
        DiagnosticKind::AmbiguousImport(_) => (
            "Two imports bring in the same name",
            "Qualify the use with the module path, or remove one import",
        ),
        DiagnosticKind::UnresolvedSuper => (
            "`super` at the top level, which has no parent module",
            "Use `project::` for the project root instead",
        ),
        DiagnosticKind::LoweringTooDeep(_) => (
            "The program is nested too deeply to compile",
            "Split it into functions",
        ),
        DiagnosticKind::Hole(_) => (
            "A `?` hole left in the program",
            "Replace it with a real expression of the expected type; holes never reach built code",
        ),
        DiagnosticKind::MisplacedCurried => (
            "`#[curried]` was used somewhere other than a parameter of `main` or of an exported function",
            "Move it to such a parameter, or remove it; every other parameter of an entrypoint is part of the solution. An export is accepted in any file, since the main file of a project (`main.rue` at the top of the entrypoint directory, or the file itself when it's compiled alone) can re-export it and build it as the program",
        ),
        DiagnosticKind::CurriedAttributeArguments => (
            "`#[curried]` was given arguments",
            "Write `#[curried]` with no parentheses",
        ),
        DiagnosticKind::CurriedAfterSolution => (
            "A `#[curried]` parameter comes after an unmarked one, but currying fills the parameter list from the left",
            "Move the marked parameters before the unmarked ones",
        ),
        DiagnosticKind::CurriedSpreadParameter => (
            "A spread parameter (`...args`) was marked `#[curried]`, but the solution is always part of the rest",
            "Remove the marker from the spread parameter",
        ),
        _ => return None,
    };

    Some((cause, write))
}

/// One bad and one fixed example for the lints agents hit most, as `(bad, fixed)` complete
/// programs.
pub fn lint_example(lint: Lint) -> Option<(&'static str, &'static str)> {
    let (bad, fixed) = match lint {
        Lint::UnusedBinding => (
            "fn main() -> Int {\n    let x = 1;\n    0\n}",
            "fn main() -> Int {\n    let _x = 1;\n    0\n}",
        ),
        Lint::UnusedImport => (
            "import std::list::length;\n\nfn main() -> Int {\n    0\n}",
            "fn main() -> Int {\n    0\n}",
        ),
        Lint::UnusedFunction => (
            "fn helper() -> Int {\n    1\n}\n\nfn main() -> Int {\n    0\n}",
            "fn main() -> Int {\n    0\n}",
        ),
        Lint::UnnecessaryCast => (
            "fn f(a: Int) -> Int {\n    a as Int\n}\n\nfn main() -> Int {\n    f(1)\n}",
            "fn f(a: Int) -> Int {\n    a\n}\n\nfn main() -> Int {\n    f(1)\n}",
        ),
        Lint::UnnecessaryReturn => (
            "fn f() -> Int {\n    return 1;\n}\n\nfn main() -> Int {\n    f()\n}",
            "fn f() -> Int {\n    1\n}\n\nfn main() -> Int {\n    f()\n}",
        ),
        Lint::ConstantCondition => (
            "fn main() -> Int {\n    if true { 1 } else { 2 }\n}",
            "fn main() -> Int {\n    1\n}",
        ),
        Lint::IdenticalBranches => (
            "fn f(x: Int) -> Int {\n    if x == 0 { 1 } else { 1 }\n}\n\nfn main() -> Int {\n    f(0)\n}",
            "fn f(_x: Int) -> Int {\n    1\n}\n\nfn main() -> Int {\n    f(1)\n}",
        ),
        Lint::ManualAssert => (
            "fn f(x: Int) -> Int {\n    if x == 0 { raise \"x\" }\n    x\n}\n\nfn main() -> Int {\n    f(1)\n}",
            "fn f(x: Int) -> Int {\n    assert x != 0;\n    x\n}\n\nfn main() -> Int {\n    f(1)\n}",
        ),
        Lint::NeedlessLetReturn => (
            "fn f() -> Int {\n    let x = 1;\n    x\n}\n\nfn main() -> Int {\n    f()\n}",
            "fn f() -> Int {\n    1\n}\n\nfn main() -> Int {\n    f()\n}",
        ),
        Lint::UnreachableCode => (
            "fn f() -> Int {\n    return 1;\n    2\n}\n\nfn main() -> Int {\n    f()\n}",
            "fn f() -> Int {\n    1\n}\n\nfn main() -> Int {\n    f()\n}",
        ),
        Lint::UnnecessaryParens => (
            "fn main() -> Int {\n    let x = (1 + 2);\n    x\n}",
            "fn main() -> Int {\n    let x = 1 + 2;\n    x\n}",
        ),
        Lint::RedundantFieldNames => (
            "struct Point {\n    x: Int,\n    y: Int,\n}\n\nfn main() -> Int {\n    let x = 1;\n    let y = 2;\n    Point { x: x, y: y }.x\n}",
            "struct Point {\n    x: Int,\n    y: Int,\n}\n\nfn main() -> Int {\n    let x = 1;\n    let y = 2;\n    Point { x, y }.x\n}",
        ),
        Lint::CollapsibleIf => (
            "fn f(a: Bool, b: Bool) -> Int {\n    if a { 1 } else { if b { 2 } else { 3 } }\n}\n\nfn main() -> Int {\n    f(true, false)\n}",
            "fn f(a: Bool, b: Bool) -> Int {\n    if a { 1 } else if b { 2 } else { 3 }\n}\n\nfn main() -> Int {\n    f(true, false)\n}",
        ),
        Lint::NeedlessBool => (
            "fn f(x: Bool) -> Bool {\n    if x { true } else { false }\n}\n\nfn main() -> Bool {\n    f(true)\n}",
            "fn f(x: Bool) -> Bool {\n    x\n}\n\nfn main() -> Bool {\n    f(true)\n}",
        ),
        Lint::BoolComparison => (
            "fn f(x: Bool) -> Int {\n    if x == true { 1 } else { 2 }\n}\n\nfn main() -> Int {\n    f(true)\n}",
            "fn f(x: Bool) -> Int {\n    if x { 1 } else { 2 }\n}\n\nfn main() -> Int {\n    f(true)\n}",
        ),
        _ => return None,
    };

    Some((bad, fixed))
}

/// The `#[error("...")]` message template of every variant of `DiagnosticKind`, parsed from
/// `kind.rs` itself, keyed by variant name and in declaration order: `(name, rendered template,
/// whether the raw template has a placeholder)`. The placeholders (`{0}`, `{name}`, ...) are
/// replaced with `…` in the rendered template.
fn templates() -> &'static [(&'static str, String, bool)] {
    static TEMPLATES: OnceLock<Vec<(&'static str, String, bool)>> = OnceLock::new();

    TEMPLATES.get_or_init(|| {
        let src = include_str!("kind.rs");
        let mut rest = src
            .split("pub enum DiagnosticKind {")
            .nth(1)
            .expect("the enum");
        let mut out: Vec<(&'static str, String, bool)> = Vec::new();

        // Each variant's `#[error(...)]` attribute comes before the variant, so iterate the
        // attributes: parse the literals of one, then read the variant name after it
        while let Some(attr) = rest.find("#[error(") {
            let mut attr_rest = &rest[attr + "#[error(".len()..];
            let mut template = String::new();

            // The attribute holds one or more adjacent string literals
            loop {
                attr_rest = attr_rest.trim_start();

                if !attr_rest.starts_with('"') {
                    break;
                }

                let mut literal = String::new();
                let mut chars = attr_rest[1..].char_indices();
                let mut close = None;

                while let Some((i, c)) = chars.next() {
                    match c {
                        '\\' => {
                            let (_, escaped) = chars.next().expect("an escape has a character");
                            literal.push(match escaped {
                                'n' => '\n',
                                't' => '\t',
                                other => other,
                            });
                        }
                        '"' => {
                            close = Some(i + 1);
                            break;
                        }
                        other => literal.push(other),
                    }
                }

                template.push_str(&literal);
                attr_rest = &attr_rest[1 + close.expect("a literal ends with a quote")..];
            }

            // The variant name is on the next line that starts with an uppercase identifier
            // (doc comments start with `///`, fields are lowercase)
            let mut name = None;

            for line in attr_rest.lines() {
                let trimmed = line.trim_start();
                let end = trimmed
                    .find(|c: char| !(c.is_ascii_alphanumeric() || c == '_'))
                    .unwrap_or(trimmed.len());

                if end > 0 && trimmed.starts_with(|c: char| c.is_ascii_uppercase()) {
                    name = Some(&trimmed[..end]);
                    break;
                }
            }

            let name = name.expect("a variant follows its #[error] attribute");

            // Render placeholders as …, keeping escaped braces {{ }} literal
            let escaped = template.replace("{{", "\u{1}").replace("}}", "\u{2}");
            let mut rendered = String::new();
            let mut chars = escaped.chars();

            while let Some(c) = chars.next() {
                if c == '{' {
                    // consume to the matching '}'
                    let mut depth = 1;

                    for c2 in chars.by_ref() {
                        if c2 == '{' {
                            depth += 1;
                        } else if c2 == '}' {
                            depth -= 1;

                            if depth == 0 {
                                break;
                            }
                        }
                    }

                    rendered.push('…');
                } else {
                    rendered.push(c);
                }
            }

            let rendered = rendered.replace('\u{1}', "{").replace('\u{2}', "}");
            // Whether the raw template had a placeholder, ignoring escaped braces {{ }}
            let has_placeholder = template.replace("{{", "").replace("}}", "").contains('{');
            out.push((name, rendered, has_placeholder));
            rest = attr_rest;
        }

        // Every variant in ALL has a template, in the same order
        assert_eq!(
            out.len(),
            DiagnosticKind::ALL.len(),
            "template count differs from ALL"
        );

        for ((name, _, _), (all_name, _)) in out.iter().zip(DiagnosticKind::ALL) {
            assert_eq!(name, all_name, "template order differs from ALL");
        }

        out
    })
}

/// Renders a diagnostic kind's message template with placeholders shown as `…`. The variant is
/// looked up by its code, which is unique.
pub fn message_template(kind: &DiagnosticKind) -> String {
    templates()
        .iter()
        .zip(DiagnosticKind::ALL)
        .find(|((_, _, _), (_, all_kind))| all_kind.code() == kind.code())
        .map_or_else(
            || kind.to_string(),
            |((_, template, _), _)| template.clone(),
        )
}

/// Escapes `|` so a table cell isn't split.
fn cell(text: &str) -> String {
    text.replace('|', "\\|")
}

/// The contents of `skills/rue/references/errors.md`: every diagnostic code, with its message
/// template and, for the common ones, the cause and the fix.
pub fn errors_md() -> String {
    let mut out = String::new();

    out.push_str("# Errors\n\n");
    out.push_str(
        "Every error `rue build` and `rue test` can report, with its stable code. Search this\n",
    );
    out.push_str(
        "file by the words in the message you saw. The `candidates` in a diagnostic's note or\n",
    );
    out.push_str("JSON `candidates` array list the names that were meant, so you copy one instead of guessing.\n");
    out.push_str(
        "`rue explain <code>` prints the same row for one code. Lint diagnostics use the lint's\n",
    );
    out.push_str("name as their code; see [lints.md](lints.md).\n\n");
    out.push_str("Size note: this file is a reference table. Search it by heading or message word instead of\n");
    out.push_str("reading it whole.\n\n");
    out.push_str("| Code | Seen (message) | Cause | Write |\n");
    out.push_str("| --- | --- | --- | --- |\n");

    for ((name, template, _), (_, kind)) in templates().iter().zip(DiagnosticKind::ALL) {
        // Lint diagnostics are listed in lints.md instead
        if *name == "Lint" {
            continue;
        }

        let (cause, write) = explain(kind).unwrap_or(("—", "—"));
        writeln!(
            out,
            "| {} | {} | {} | {} |",
            kind.code(),
            cell(template),
            cause,
            write
        )
        .unwrap();
    }

    out
}

/// The contents of `skills/rue/references/lints.md`: every lint and group with its default
/// level and description, plus a bad and a fixed example for the common ones.
pub fn lints_md() -> String {
    let mut out = String::new();

    out.push_str("# Lints\n\n");
    out.push_str("Every lint, with its stable name (use it in `Rue.toml` or `#![warn(...)]` attributes), its\n");
    out.push_str("default level, and what it reports. `rue lints` prints the same tables in the terminal.\n\n");
    out.push_str(
        "Size note: this file is a reference table. Search it by heading or lint name instead of\n",
    );
    out.push_str("reading it whole.\n\n");
    out.push_str("| Lint | Default | Description |\n");
    out.push_str("| --- | --- | --- |\n");

    for lint in Lint::ALL {
        writeln!(
            out,
            "| `{}` | {} | {} |",
            lint.name(),
            lint.default_level(),
            cell(lint.description())
        )
        .unwrap();
    }

    out.push_str("\n## Groups\n\n");
    out.push_str("| Group | Description | Lints |\n");
    out.push_str("| --- | --- | --- |\n");

    for group in LintGroup::ALL {
        let lints = group
            .lints()
            .iter()
            .map(|lint| format!("`{}`", lint.name()))
            .collect::<Vec<_>>()
            .join(", ");
        writeln!(
            out,
            "| `{}` | {} | {} |",
            group.name(),
            cell(group.description()),
            lints
        )
        .unwrap();
    }

    out.push_str("\n## Common lints, with examples\n\n");
    out.push_str("Each example is a complete program: the bad one triggers the lint, the fixed one doesn't.\n\n");
    out.push_str("| Lint | Bad | Fixed |\n");
    out.push_str("| --- | --- | --- |\n");

    for lint in Lint::ALL {
        if let Some((bad, fixed)) = lint_example(*lint) {
            writeln!(
                out,
                "| `{}` | `{}` | `{}` |",
                lint.name(),
                cell(&bad.replace('\n', " ")),
                cell(&fixed.replace('\n', " "))
            )
            .unwrap();
        }
    }

    out
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::{fs, path::Path};

    fn skill_file(name: &str) -> std::path::PathBuf {
        Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../skills/rue/references")
            .join(name)
    }

    /// Regenerates the skill's reference file when run with `BLESS=1` (recreating it if it's
    /// missing), and checks it matches otherwise, so the files can't drift from the codes,
    /// templates and lints.
    fn check(generated: &str, name: &str) {
        let path = skill_file(name);

        if std::env::var("BLESS").as_deref() == Ok("1") {
            fs::write(&path, generated).unwrap();
            return;
        }

        let expected = fs::read_to_string(&path).unwrap();

        assert_eq!(
            generated, expected,
            "{name} is out of date; run `BLESS=1 cargo test -p rue-diagnostic`"
        );
    }

    #[test]
    fn errors_md_matches_the_skill_file() {
        check(&errors_md(), "errors.md");
    }

    #[test]
    fn lints_md_matches_the_skill_file() {
        check(&lints_md(), "lints.md");
    }

    #[test]
    fn every_code_has_a_template_row() {
        let md = errors_md();

        for ((_, template, has_placeholder), (_, kind)) in
            templates().iter().zip(DiagnosticKind::ALL)
        {
            if matches!(kind, DiagnosticKind::Lint { .. }) {
                continue;
            }

            let row = md
                .lines()
                .find(|l| l.starts_with(&format!("| {} |", kind.code())))
                .unwrap_or_else(|| panic!("missing {}", kind.code()));
            // The message cell is the template exactly as rendered
            assert!(
                row.contains(&cell(template)),
                "message cell drifted from the template in {row}"
            );
            // A variant whose #[error] has a placeholder shows …, never a sample value
            if *has_placeholder {
                assert!(row.contains('…'), "placeholder not rendered as … in {row}");
            }
        }
    }
}
