//! Shared helpers for the lints that analyze the functions the solution's arguments bind to
//! (`unchecked_shape`, `malleable_condition`, `passthrough_conditions`, `unbound_announcement`,
//! `unchecked_recreate`, `singleton_parity` and `unsigned_fee`).

use std::collections::HashSet;

use rue_hir::{Database, FunctionKind, FunctionSymbol, Hir, Symbol, SymbolId};

use crate::{LintContext, LintInput};

/// The functions the solution's arguments bind to, without tests and externals, with exported
/// constants followed to the function they name, deduplicated, in source order.
///
/// Every file's `main` (each file can be built on its own) and the main file's exports, with
/// re-exports resolved to the declaration they name, so a function re-exported from another file
/// is checked whatever file its body is in. An exported constant that names a function is built
/// as that function, so it's followed to the function through casts and constant aliases (a
/// constant whose value is a block, an `if` or a field access isn't). Tests and external
/// functions are excluded.
///
/// Each lint keeps its own filter for entrypoints where the lint is allowed: the analysis is the
/// expensive part, and nothing it finds there would be reported.
pub(crate) fn solution_functions(
    cx: &LintContext<'_>,
    input: &LintInput<'_>,
) -> Vec<(SymbolId, FunctionSymbol)> {
    let tests: HashSet<SymbolId> = cx.db().tests().map(|test| test.symbol).collect();

    let mut functions = Vec::new();
    for &symbol in input.solution_entrypoints {
        if tests.contains(&symbol) {
            continue;
        }
        match cx.db().symbol(symbol) {
            Symbol::Function(function) => {
                if function.kind == FunctionKind::External {
                    continue;
                }
                functions.push((symbol, function.clone()));
            }
            Symbol::Constant(constant) => {
                let mut value = constant.value.hir;
                let mut seen = HashSet::from([symbol]);
                loop {
                    if let Hir::Cast(inner) = cx.db().hir(value) {
                        value = *inner;
                    } else if let Hir::Reference(next) = cx.db().hir(value)
                        && let Symbol::Constant(c) = cx.db().symbol(*next)
                        && seen.insert(*next)
                    {
                        value = c.value.hir;
                    } else {
                        break;
                    }
                }
                if let Hir::Reference(function) | Hir::Lambda(function) = cx.db().hir(value)
                    && let Symbol::Function(f) = cx.db().symbol(*function)
                    && f.kind != FunctionKind::External
                    && !tests.contains(function)
                {
                    functions.push((*function, f.clone()));
                }
            }
            _ => {}
        }
    }

    let mut seen = HashSet::new();
    functions.retain(|(symbol, _)| seen.insert(*symbol));

    // Report in source order, so the diagnostics don't depend on hash iteration order
    functions.sort_by_key(|(_, function)| {
        cx.db()
            .hir_srcloc(function.body)
            .map(|srcloc| (format!("{:?}", srcloc.source.kind), srcloc.span.start))
            .unwrap_or_default()
    });

    functions
}

/// The name of a parameter.
pub(crate) fn parameter_name(db: &Database, parameter: SymbolId) -> Option<String> {
    let Symbol::Parameter(symbol) = db.symbol(parameter) else {
        return None;
    };
    symbol.name.as_ref().map(|name| name.text().to_string())
}
