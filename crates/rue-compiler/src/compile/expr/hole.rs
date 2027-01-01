use rue_ast::{AstExpr, AstHoleExpr, AstNode};
use rue_diagnostic::{DiagnosticKind, DiagnosticSeverity, Note};
use rue_hir::{Item, Namespace, Value};
use rue_types::TypeId;

use crate::Compiler;

/// The expected type to give a condition (`if`, `for` filter, match guard, `assert`): `Bool`, but
/// only when the condition is itself a hole, so that `if ? { }` reports `Bool` as the expected type
/// without changing how any other expression is inferred.
pub(crate) fn condition_hole_expected(condition: &AstExpr, ctx: &Compiler) -> Option<TypeId> {
    if matches!(condition, AstExpr::HoleExpr(_)) {
        Some(ctx.builtins().types.bool)
    } else {
        None
    }
}

/// Compiles a `?` hole: a placeholder for a value that isn't written yet. The hole never reaches
/// generated code, since it compiles to the unresolved placeholder, whose codegen is refused, and
/// it's always reported: as an error, unless holes are allowed (`rue check --allow-holes`), in
/// which case the diagnostic is a warning that prints the expected type and what's in scope.
pub fn compile_hole_expr(
    ctx: &mut Compiler,
    expr: &AstHoleExpr,
    expected_type: Option<TypeId>,
) -> Value {
    let expected = match expected_type {
        Some(ty) => format!(
            ", expected a value of type `{}`",
            ctx.type_name(ty).replace(rue_types::UNRESOLVED, "?")
        ),
        None => ", and the type needed here isn't known".to_string(),
    };

    // The value names in scope, innermost scope first, so that a shadowed name is listed with the
    // binding that's actually in effect here. The scopes outside the file (the builtins and the
    // prelude) are skipped: they're the standard library, not this program's bindings
    let outer = ctx.file_outer_scope();
    let mut bindings: Vec<String> = Vec::new();
    let mut seen = std::collections::HashSet::new();
    for scope in ctx.scope_stack().into_iter().rev() {
        if Some(scope) == outer {
            break;
        }
        for (name, item) in ctx.scope(scope).items(Namespace::Value) {
            let Item::Value(symbol) = item else {
                continue;
            };
            if ctx.is_error_item(item) || !seen.insert(name.clone()) {
                continue;
            }
            let ty = ctx.symbol_type(symbol);
            // A binding whose type is unresolved is one whose value is (or depends on) a hole,
            // so show its type as the hole rather than as `{unresolved}`
            let ty_name = if ty == ctx.builtins().types.unresolved {
                "?".to_string()
            } else {
                ctx.type_name(ty).replace(rue_types::UNRESOLVED, "?")
            };
            bindings.push(format!("`{name}: {ty_name}`"));
        }
    }

    let allow_holes = ctx.options().allow_holes;
    let diagnostic = ctx.diagnostic(expr.syntax(), DiagnosticKind::Hole(expected));
    diagnostic.severity = if allow_holes {
        DiagnosticSeverity::Warning
    } else {
        DiagnosticSeverity::Error
    };
    if bindings.is_empty() {
        diagnostic.notes.push(Note::new("nothing is in scope here"));
    } else {
        diagnostic
            .notes
            .push(Note::new(format!("in scope: {}", bindings.join(", "))));
    }

    ctx.unresolved()
}
