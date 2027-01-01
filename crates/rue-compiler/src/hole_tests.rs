//! Tests for holes (`?`): a hole is reported with the type expected where it is and what's in
//! scope there, it's an error unless holes are allowed (`rue check --allow-holes`), and it never
//! reaches generated code, since it compiles to the unresolved placeholder, whose codegen is
//! refused even when the hole itself is only a warning.

use std::{path::PathBuf, sync::Arc};

use clvmr::Allocator;
use rue_diagnostic::{Diagnostic, DiagnosticKind, DiagnosticSeverity, Source, SourceKind};
use rue_options::CompilerOptions;

use crate::{
    Compiler, Error, File, FileTree, test_utils::Compiled, test_utils::compile_with_options,
};

const SOURCE: &str = "fn add(a: Int, b: Int) -> Int {\n    a + b\n}\n\nfn main() -> Int {\n    let x = 5;\n    add(x, ?)\n}\n";

fn compile(source: &str, allow_holes: bool) -> Compiled {
    compile_with_options(
        source,
        CompilerOptions {
            allow_holes,
            ..CompilerOptions::default()
        },
    )
}

/// The diagnostics that are holes, ignoring any lints.
fn holes(compiled: &Compiled) -> Vec<&Diagnostic> {
    compiled
        .diagnostics
        .iter()
        .filter(|diagnostic| matches!(diagnostic.kind, DiagnosticKind::Hole(..)))
        .collect()
}

/// Compiles the source like the CLI does, keeping the diagnostics on the compiler, so that codegen
/// sees them.
fn compile_for_codegen(source: &str, allow_holes: bool) -> (Compiler, FileTree) {
    let options = CompilerOptions {
        std: false,
        allow_holes,
        ..CompilerOptions::default()
    };
    let mut ctx = Compiler::new(options);
    let source = Source::new(Arc::from(source), SourceKind::File("main.rue".to_string()));
    let tree = FileTree::File(File::new(&mut ctx, "main".to_string(), source));
    tree.compile(&mut ctx);
    (ctx, tree)
}

fn codegen(ctx: &mut Compiler, tree: &FileTree) -> Result<Option<clvmr::NodePtr>, Error> {
    let kind = SourceKind::File("main.rue".to_string());
    tree.main(ctx, &mut Allocator::new(), &kind, PathBuf::from("."))
}

/// A hole is an error by default, with the type expected at the hole, and the value names in scope
/// innermost first.
#[test]
fn a_hole_is_an_error_by_default() {
    let compiled = compile(SOURCE, false);

    let holes = holes(&compiled);
    assert_eq!(holes.len(), 1, "{:?}", compiled.diagnostics);
    let diagnostic = holes[0];
    assert_eq!(diagnostic.severity, DiagnosticSeverity::Error);
    assert_eq!(
        diagnostic.kind.to_string(),
        "a hole `?`, expected a value of type `Int`"
    );
    assert_eq!(compiled.errors().len(), 1);
    assert_eq!(
        diagnostic.notes[0].message,
        "in scope: `x: 5`, `add: fn(a: Int, b: Int) -> Int`, `main: fn() -> Int`"
    );
    assert!(compiled.has_errors());
}

/// With holes allowed, the same hole is a warning and the program has no errors — but it still
/// can't be built, since the hole compiles to the unresolved placeholder.
#[test]
fn a_hole_is_a_warning_when_allowed() {
    let compiled = compile(SOURCE, true);

    let holes = holes(&compiled);
    assert_eq!(holes.len(), 1, "{:?}", compiled.diagnostics);
    assert_eq!(holes[0].severity, DiagnosticSeverity::Warning);
    assert!(!compiled.has_errors());
}

/// Without an expected type at the hole, the diagnostic says that it isn't known, and a
/// binding whose value is a hole is shown with `?` as its type.
#[test]
fn a_hole_without_an_expected_type() {
    let compiled = compile(
        "fn main() -> Int {\n    let y = ?;\n    let z: Int = ?;\n    z\n}",
        true,
    );

    let holes = holes(&compiled);
    assert_eq!(holes.len(), 2, "{:?}", compiled.diagnostics);
    assert_eq!(
        holes[0].kind.to_string(),
        "a hole `?`, and the type needed here isn't known"
    );
    assert_eq!(holes[0].notes[0].message, "in scope: `main: fn() -> Int`");
    assert_eq!(
        holes[1].kind.to_string(),
        "a hole `?`, expected a value of type `Int`"
    );
    assert_eq!(
        holes[1].notes[0].message,
        "in scope: `y: ?`, `main: fn() -> Int`"
    );
}

/// The hole's type is assignable to every type, so `let z: Int = ?` is no error of its own: the
/// only diagnostic is the hole itself.
#[test]
fn a_hole_type_checks_against_the_expected_type() {
    let compiled = compile("fn main() -> Int {\n    let z: Int = ?;\n    z\n}", true);
    assert_eq!(holes(&compiled).len(), 1);
    assert!(!compiled.has_errors());
}

/// A hole never reaches generated code: with holes allowed there are no errors, so codegen is
/// reached, and it refuses because of the placeholder the hole compiled to. Debug builds panic on
/// the same check, release builds return `UnresolvedCodegen`.
#[test]
#[cfg_attr(
    debug_assertions,
    should_panic(expected = "without an error (the first placeholder was made at")
)]
fn a_hole_never_reaches_generated_code_even_when_allowed() {
    let (mut ctx, tree) = compile_for_codegen("fn main() -> Int { ? }", true);
    assert!(!ctx.has_errors());
    assert!(matches!(
        codegen(&mut ctx, &tree),
        Err(Error::UnresolvedCodegen)
    ));
}

/// Without holes allowed, the hole's error stops codegen before the placeholder check.
#[test]
fn a_hole_is_an_error_so_build_fails_before_codegen() {
    let (mut ctx, tree) = compile_for_codegen("fn main() -> Int { ? }", false);
    assert!(ctx.has_errors());
    assert!(matches!(
        codegen(&mut ctx, &tree),
        Err(Error::CompilationFailed)
    ));
}

/// A hole that leaves a generic of the call uninferred is still reported: its own diagnostic names
/// the generic, which must not make it count as a follow-on error of another one and get dropped.
#[test]
fn a_hole_as_a_generic_call_argument_is_still_reported() {
    // Nothing else infers `T`, so the hole's own message names it
    let source =
        "fn id<T>(x: T) -> T {\n    x\n}\n\nfn main() -> Int {\n    let y = id(?);\n    1\n}\n";

    let compiled = compile(source, false);
    let reported = holes(&compiled);
    assert_eq!(reported.len(), 1, "{:?}", compiled.diagnostics);
    assert_eq!(reported[0].severity, DiagnosticSeverity::Error);
    assert_eq!(
        reported[0].kind.to_string(),
        "a hole `?`, expected a value of type `T`"
    );
    assert!(compiled.has_errors());

    // With holes allowed the same hole is a warning, and nothing is an error
    let compiled = compile(source, true);
    let allowed = holes(&compiled);
    assert_eq!(allowed.len(), 1, "{:?}", compiled.diagnostics);
    assert_eq!(allowed[0].severity, DiagnosticSeverity::Warning);
    assert!(!compiled.has_errors(), "{:?}", compiled.diagnostics);
}

/// An allowed hole in a const expression must not reach const evaluation (which has no value
/// for it and would panic in debug builds): the run reports the holes and nothing else.
#[test]
fn an_allowed_hole_in_a_const_expression_stops_const_eval() {
    let compiled = compile(
        "const FEE: Int = ?;\nconst DOUBLE: Int = const { FEE * 2 };\nfn main() -> Int {\n    DOUBLE\n}\n",
        true,
    );
    let holes = holes(&compiled);
    assert_eq!(holes.len(), 1, "{:?}", compiled.diagnostics);
    assert_eq!(holes[0].severity, DiagnosticSeverity::Warning);
    assert!(
        !compiled.has_errors(),
        "an allowed hole in a const must not also error: {:?}",
        compiled.diagnostics
    );
    assert!(
        compiled
            .diagnostics
            .iter()
            .all(|diagnostic| !diagnostic.kind.to_string().contains("{unresolved}")),
        "no diagnostic may mention the unresolved type: {:?}",
        compiled.diagnostics
    );
}

/// A type that contains a hole shows the hole as `?`, not as `{unresolved}`, both in the expected
/// type and in the scope note — and no other error about the unresolved type is reported.
#[test]
fn unresolved_types_are_shown_as_holes_not_leaked() {
    let compiled = compile("fn main() -> Int {\n    let l = (?, 1);\n    ?\n}\n", true);
    let holes = holes(&compiled);
    assert_eq!(holes.len(), 2, "{:?}", compiled.diagnostics);
    assert!(
        !compiled.has_errors(),
        "the pair type's hole part must not add an assignability error: {:?}",
        compiled.diagnostics
    );
    assert!(
        holes[1].notes[0].message.contains("`l: (?, 1)`"),
        "note: {}",
        holes[1].notes[0].message
    );
    assert!(
        compiled
            .diagnostics
            .iter()
            .all(|diagnostic| !diagnostic.kind.to_string().contains("{unresolved}"))
    );
}

/// A hole whose expected type contains another hole is reported too, with `?` for that part.
#[test]
fn a_hole_expecting_a_type_with_another_hole_is_still_reported() {
    let source = "fn same<T>(a: T, b: T) -> Int {\n    1\n}\n\nfn main() -> Int {\n    let l = (?, 1);\n    same(l, ?)\n}\n";

    for allow_holes in [false, true] {
        let compiled = compile(source, allow_holes);
        let holes = holes(&compiled);
        assert_eq!(holes.len(), 2, "{:?}", compiled.diagnostics);
        assert_eq!(
            holes[1].kind.to_string(),
            "a hole `?`, expected a value of type `(?, 1)`"
        );
    }
}

/// The errors that aren't holes, as they're shown.
fn other_errors(compiled: &Compiled) -> Vec<String> {
    compiled
        .diagnostics
        .iter()
        .filter(|diagnostic| {
            diagnostic.severity == DiagnosticSeverity::Error
                && !matches!(diagnostic.kind, DiagnosticKind::Hole(..))
        })
        .map(Diagnostic::text)
        .collect()
}

/// A hole fits any type, so an error that shows a type with a hole in it is about the rest of the
/// type. It's reported, since no value for the hole would fix it.
#[test]
fn a_hole_does_not_hide_other_errors() {
    for (source, expected) in [
        (
            "fn sum(list: List<Int>) -> Int { list is nil; 1 }\nfn main() -> Int { sum([1, ?, \"x\"]) }",
            "Cannot assign `(1, (?, (\"x\", nil)))` to `List<Int>` without a cast, since they are semantically different",
        ),
        (
            "fn take(pair: (Int, Int)) -> Int { pair.first }\nfn main() -> Int { take((?, \"hello\")) }",
            "Cannot assign `(?, \"hello\")` to `(Int, Int)` without a cast, since they are semantically different",
        ),
        (
            "fn main() -> Int { let l = (?, 1); l.nope }",
            "Unknown field `nope` on type `(?, 1)`",
        ),
        (
            "fn main() -> Int { let l = (?, 1); l }",
            "Cannot assign `(?, 1)` to `Int`, since they are incompatible",
        ),
        (
            "fn main() -> Int { if 5 && ? { 1 } else { 0 } }",
            "Cannot use `&&` operator with `5` and `?`",
        ),
        (
            "fn main() -> Int { if ? || 5 { 1 } else { 0 } }",
            "Cannot use `||` operator with `?` and `5`",
        ),
    ] {
        for allow_holes in [false, true] {
            let compiled = compile(source, allow_holes);
            assert_eq!(holes(&compiled).len(), 1, "{source}");
            assert_eq!(other_errors(&compiled), [expected], "{source}");
        }
    }
}

/// An error that follows from another one, rather than from a hole, is still left out.
#[test]
fn a_hole_does_not_bring_back_errors_that_follow_from_others() {
    let compiled = compile(
        "fn main() -> Int { let l = (missing, 1); let m = (?, l); m }",
        true,
    );
    assert_eq!(holes(&compiled).len(), 1);
    assert_eq!(other_errors(&compiled), ["Undeclared symbol `missing`"]);

    let compiled = compile(
        "fn main(n: Int) -> Int { if missing & n { 1 } else { 0 } }",
        false,
    );
    assert_eq!(
        other_errors(&compiled),
        [
            "Undeclared symbol `missing`",
            "Cannot assign `Int` to `Bool` without a type guard, since the value isn't always a valid `Bool`"
        ]
    );
}

/// A hole in one branch doesn't stop the value from being spread as the struct that it is in the
/// other.
#[test]
fn a_hole_in_a_branch_can_be_spread() {
    let source = |other: &str| {
        format!(
            "struct Point {{ x: Int, y: Int }}\nfn main(a: Bool, point: Point) -> Point {{ Point {{ ...if a {{ ? }} else {{ {other} }}, y: 5 }} }}"
        )
    };
    let compiled = compile(&source("point"), true);
    assert_eq!(holes(&compiled).len(), 1);
    assert_eq!(other_errors(&compiled), [""; 0]);

    let compiled = compile(&source("1"), true);
    assert_eq!(other_errors(&compiled).len(), 1);
}

/// Only the const expressions that need the hole's value aren't evaluated.
#[test]
fn a_hole_does_not_stop_other_const_expressions() {
    let compiled = compile(
        "const BAD: Int = const { 1 / 0 };\nfn main() -> Int { BAD + ? }",
        true,
    );
    assert_eq!(holes(&compiled).len(), 1);
    assert_eq!(
        other_errors(&compiled),
        ["Const expression failed to evaluate: Division by zero"]
    );

    // `B` would divide by zero if `A` were evaluated as something else
    let compiled = compile(
        "const A: Int = const { ? };\nconst B: Int = const { 1 / A };\nfn main() -> Int { B }",
        true,
    );
    assert_eq!(holes(&compiled).len(), 1);
    assert_eq!(other_errors(&compiled), [""; 0]);
}

/// A bare hole as a condition reports `Bool` as the expected type.
#[test]
fn a_hole_as_a_condition_expects_bool() {
    for source in [
        "fn main() -> Int {\n    if ? {\n        1\n    } else {\n        2\n    }\n}\n",
        "fn main() -> Int {\n    if ? {\n        return 1;\n    }\n    2\n}\n",
        "fn main() {\n    assert ?;\n}\n",
        "fn main(xs: List<Int>) -> List<Int> {\n    for x in xs if ? {\n        x\n    }\n}\n",
        "fn main(a: Int) -> Int {\n    match a {\n        0 if ? => 1,\n        _ => 2,\n    }\n}\n",
    ] {
        let compiled = compile(source, true);
        let holes = holes(&compiled);
        assert_eq!(
            holes.len(),
            1,
            "source: {source}, {:?}",
            compiled.diagnostics
        );
        assert_eq!(
            holes[0].kind.to_string(),
            "a hole `?`, expected a value of type `Bool`",
            "source: {source}"
        );
    }
}

/// A name whose import failed is bound to an error item, which is left out of the note.
#[test]
fn failed_imports_are_left_out_of_the_note() {
    let compiled = compile("import bogus::foo;\nfn main() -> Int {\n    ?\n}\n", true);
    let holes = holes(&compiled);
    assert_eq!(holes.len(), 1, "{:?}", compiled.diagnostics);
    assert!(
        !holes[0].notes[0].message.contains("foo"),
        "note: {}",
        holes[0].notes[0].message
    );
}

/// A shadowed name is listed once, with the binding that's in effect at the hole.
#[test]
fn a_shadowed_name_is_listed_once_with_the_inner_binding() {
    let compiled = compile(
        "fn main() -> Int {\n    let x = 5;\n    let f = fn(): Int => {\n        let x = \"s\";\n        ?\n    };\n    f()\n}\n",
        true,
    );
    let holes = holes(&compiled);
    assert_eq!(holes.len(), 1, "{:?}", compiled.diagnostics);
    let note = &holes[0].notes[0].message;
    assert!(note.contains("`x: \"s\"`"), "note: {note}");
    assert!(
        !note.contains("`x: 5`"),
        "the shadowed binding must not be listed: {note}"
    );
}

/// A hole as an operand of `&&`, `||`, `&` or `|` doesn't drop the other operand's narrowing:
/// the result is still a Bool (the resolved operand decides the overload for `&` and `|`), and
/// a truthy `&&` result still implies both operands held, so the branches keep the guard.
#[test]
fn a_hole_in_a_logic_operator_keeps_the_other_operands_narrowing() {
    for (operator, branch) in [
        ("&&", "if x is (Int, Int) && ? { x.first } else { 0 }"),
        ("&", "if x is (Int, Int) & ? { x.first } else { 0 }"),
    ] {
        let source = format!("fn main(x: Int | (Int, Int)) -> Int {{\n    {branch}\n}}\n");
        let compiled = compile(&source, true);
        assert!(
            !compiled.has_errors(),
            "{operator}: {}",
            compiled.errors().join("\n")
        );
        assert_eq!(holes(&compiled).len(), 1, "{operator}");
    }

    // `||` and `|` keep the else narrowing: a falsy result implies both operands were falsy
    for (operator, branch) in [
        ("||", "if !(x is (Int, Int)) || ? { return 0; } x.first"),
        ("|", "if !(x is (Int, Int)) | ? { return 0; } x.first"),
    ] {
        let source = format!("fn main(x: Int | (Int, Int)) -> Int {{\n    {branch}\n}}\n");
        let compiled = compile(&source, true);
        assert!(
            !compiled.has_errors(),
            "{operator}: {}",
            compiled.errors().join("\n")
        );
        assert_eq!(holes(&compiled).len(), 1, "{operator}");
    }
}

/// The operands of `&&` and `||` are always Bools, so a hole there is reported with that
/// expected type rather than without one.
#[test]
fn a_hole_in_a_logic_operator_is_expected_to_be_a_bool() {
    let compiled = compile(
        "fn main(x: Int | (Int, Int)) -> Int {\n    if x is (Int, Int) && ? { x.first } else { 0 }\n}\n",
        true,
    );
    let holes = holes(&compiled);
    assert_eq!(holes.len(), 1);
    assert_eq!(
        holes[0].kind.to_string(),
        "a hole `?`, expected a value of type `Bool`"
    );
}

/// Holes on both sides are both reported.
#[test]
fn holes_on_both_sides_of_a_logic_operator() {
    let compiled = compile(
        "fn main() -> Int {\n    if ? && ? { 1 } else { 0 }\n}\n",
        true,
    );
    assert_eq!(holes(&compiled).len(), 2);
}
