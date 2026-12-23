//! `#[curried]` on the parameters of an entrypoint declares the trust boundary of a puzzle: the
//! marked values are fixed when the coin is created, and every unmarked parameter of `main` is
//! chosen by whoever provides the solution. The marker never changes the compiled program.

use rue_diagnostic::DiagnosticKind;
use rue_hir::{ParameterSymbol, Symbol};

use crate::test_utils::compile;

/// The `curried` flags of the parameters of the function at `path`, in order.
fn curried_flags(compiled: &crate::test_utils::Compiled, path: &str) -> Vec<bool> {
    let symbol = compiled.symbol(path);
    let Symbol::Function(function) = compiled.ctx.symbol(symbol) else {
        panic!("`{path}` isn't a function");
    };
    function
        .parameters
        .iter()
        .map(|&parameter| {
            let Symbol::Parameter(ParameterSymbol { curried, .. }) = compiled.ctx.symbol(parameter)
            else {
                panic!("a parameter of `{path}` isn't a parameter");
            };
            *curried
        })
        .collect()
}

#[test]
fn curried_marker_on_main_is_recorded_and_compiles_clean() {
    let compiled = compile("fn main(#[curried] a: Int, b: Int) -> Int { a + b }");
    compiled.assert_no_errors();
    assert_eq!(curried_flags(&compiled, "main"), vec![true, false]);
}

#[test]
fn curried_marker_on_an_export_is_recorded() {
    let compiled = compile(
        "export fn spend(#[curried] owner: Int, amount: Int) -> Int { owner + amount }\nfn main() -> Int { 1 }",
    );
    compiled.assert_no_errors();
    assert_eq!(curried_flags(&compiled, "spend"), vec![true, false]);
}

#[test]
fn curried_marker_does_not_change_the_program() {
    let marked = "fn main(#[curried] a: Int, b: Int) -> Int { (a * 2) + b }";
    let plain = "fn main(a: Int, b: Int) -> Int { (a * 2) + b }";
    let mut marked = compile(marked);
    let mut plain = compile(plain);
    assert_eq!(marked.main_program(), plain.main_program());
}

#[test]
fn curried_on_a_helper_function_is_an_error() {
    let compiled =
        compile("fn helper(#[curried] x: Int) -> Int { x }\nfn main() -> Int { helper(1) }");
    assert!(
        compiled
            .diagnostics
            .iter()
            .any(|d| matches!(d.kind, DiagnosticKind::MisplacedCurried)),
        "diagnostics: {:?}",
        compiled.errors()
    );
    // The marker is not recorded
    assert_eq!(curried_flags(&compiled, "helper"), vec![false]);
}

#[test]
fn curried_on_a_main_in_a_nested_module_is_an_error() {
    let compiled = compile(
        "mod m {\n    fn main(#[curried] x: Int) -> Int { x }\n}\nfn main() -> Int { m::main(1) }",
    );
    assert!(
        compiled
            .diagnostics
            .iter()
            .any(|d| matches!(d.kind, DiagnosticKind::MisplacedCurried)),
        "diagnostics: {:?}",
        compiled.errors()
    );
}

#[test]
fn curried_on_an_exported_function_in_a_nested_module_is_recorded() {
    // An export is accepted in any file and at any nesting, since the main file of a project
    // can re-export it and build it as the program; on a function that isn't re-exported the
    // marker is inert
    let compiled = compile(
        "mod m {\n    export fn spend(#[curried] x: Int) -> Int { x }\n}\nfn main() -> Int { m::spend(1) }",
    );
    assert!(
        !compiled
            .diagnostics
            .iter()
            .any(|d| matches!(d.kind, DiagnosticKind::MisplacedCurried)),
        "diagnostics: {:?}",
        compiled.errors()
    );
    assert_eq!(curried_flags(&compiled, "m::spend"), vec![true]);
}

#[test]
fn curried_with_arguments_is_an_error() {
    let compiled = compile("fn main(#[curried(x)] y: Int) -> Int { y }");
    assert!(
        compiled
            .diagnostics
            .iter()
            .any(|d| matches!(d.kind, DiagnosticKind::CurriedAttributeArguments)),
        "diagnostics: {:?}",
        compiled.errors()
    );
}

#[test]
fn lint_attributes_still_cant_go_on_parameters() {
    let compiled = compile("fn main(#[allow(unused_parameter)] x: Int) -> Int { 1 }");
    assert!(
        compiled
            .diagnostics
            .iter()
            .any(|d| matches!(d.kind, DiagnosticKind::MisplacedAttribute)),
        "diagnostics: {:?}",
        compiled.errors()
    );
}

#[test]
fn curried_marker_on_a_puzzle_shaped_entrypoint() {
    let compiled = compile(
        "fn main(#[curried] destination: Bytes32, amount: Bytes32, memo: Bytes32) -> Bytes { destination + amount + memo }",
    );
    compiled.assert_no_errors();
    assert_eq!(curried_flags(&compiled, "main"), vec![true, false, false]);
}

#[test]
fn curried_after_an_unmarked_parameter_is_an_error() {
    // Currying fills the parameter list from the left, so marked parameters must be a prefix
    let compiled = compile("fn main(sig: Int, #[curried] key: Int) -> Int { sig + key }");
    assert!(
        compiled
            .diagnostics
            .iter()
            .any(|d| matches!(d.kind, DiagnosticKind::CurriedAfterSolution)),
        "diagnostics: {:?}",
        compiled.errors()
    );
    // A prefix of marked parameters is fine
    let compiled =
        compile("fn main(#[curried] a: Int, #[curried] b: Int, c: Int) -> Int { a + b + c }");
    compiled.assert_no_errors();
    assert_eq!(curried_flags(&compiled, "main"), vec![true, true, false]);
}

#[test]
fn curried_on_a_spread_parameter_is_an_error() {
    let compiled =
        compile("fn main(#[curried] a: Int, #[curried] ...args: Any) -> Any { (a, args) }");
    assert!(
        compiled
            .diagnostics
            .iter()
            .any(|d| matches!(d.kind, DiagnosticKind::CurriedSpreadParameter)),
        "diagnostics: {:?}",
        compiled.errors()
    );
    assert_eq!(curried_flags(&compiled, "main"), vec![true, false]);
}

#[test]
fn curried_on_a_test_function_is_an_error() {
    // `test fn t` was already rejected; `test fn main` and `export test fn` are the cases this
    // guards, since they look like entrypoints
    for source in [
        "fn main() -> Int { 1 }\ntest fn t(#[curried] x: Int) { assert x == 0; }",
        "test fn main(#[curried] x: Int) { assert x == 0; }",
        "fn main() -> Int { 1 }\nexport test fn t(#[curried] x: Int) { assert x == 0; }",
    ] {
        let compiled = compile(source);
        assert!(
            compiled
                .diagnostics
                .iter()
                .any(|d| matches!(d.kind, DiagnosticKind::MisplacedCurried)),
            "no E0123 for: {source}: {:?}",
            compiled.errors()
        );
    }
}

#[test]
fn curried_on_a_non_final_spread_is_an_error_too() {
    let compiled = compile("fn main(#[curried] ...s: Any, #[curried] b: Int) -> Any { (b, s) }");
    assert!(
        compiled
            .diagnostics
            .iter()
            .any(|d| matches!(d.kind, DiagnosticKind::CurriedSpreadParameter)),
        "diagnostics: {:?}",
        compiled.errors()
    );
    assert_eq!(curried_flags(&compiled, "main"), vec![false, true]);
}

#[test]
fn a_malformed_marker_does_not_make_the_next_one_after_solution() {
    // `#[curried()]` on x is E0124, but x still counts as marked, so y doesn't get a false E0125
    let compiled = compile("fn main(#[curried()] x: Int, #[curried] y: Int) -> Int { x + y }");
    assert!(
        compiled
            .diagnostics
            .iter()
            .any(|d| matches!(d.kind, DiagnosticKind::CurriedAttributeArguments)),
        "diagnostics: {:?}",
        compiled.errors()
    );
    assert!(
        !compiled
            .diagnostics
            .iter()
            .any(|d| matches!(d.kind, DiagnosticKind::CurriedAfterSolution)),
        "false E0125: {:?}",
        compiled.errors()
    );
}

#[test]
fn curried_with_empty_parentheses_is_an_error() {
    let compiled = compile("fn main(#[curried()] x: Int) -> Int { x }");
    assert!(
        compiled
            .diagnostics
            .iter()
            .any(|d| matches!(d.kind, DiagnosticKind::CurriedAttributeArguments)),
        "diagnostics: {:?}",
        compiled.errors()
    );
}
