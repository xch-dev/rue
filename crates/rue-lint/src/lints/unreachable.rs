use rue_diagnostic::{Applicability, Lint, Note, SrcLoc, Suggestion};
use rue_hir::{Block, Hir, HirId, Statement, Symbol};

use crate::{HirLintPass, LintContext, text::encloses};

/// Code after a statement that never finishes, such as a `return` or `raise`, is never evaluated.
#[derive(Debug, Default)]
pub(crate) struct UnreachableCode {
    /// The code that has been reported as unreachable, so that blocks inside of it aren't
    /// reported again.
    reported: Vec<SrcLoc>,
}

impl HirLintPass for UnreachableCode {
    fn lints(&self) -> &'static [Lint] {
        &[Lint::UnreachableCode]
    }

    fn check_hir(&mut self, cx: &mut LintContext<'_>, hir: HirId, node: &Hir) {
        let Hir::Block(block) = node else {
            return;
        };

        if let Some(srcloc) = cx.db().hir_srcloc(hir)
            && self
                .reported
                .iter()
                .any(|reported| encloses(reported, srcloc))
        {
            return;
        }

        let Some(index) = block
            .statements
            .iter()
            .position(|statement| diverges(cx, statement))
        else {
            return;
        };

        let diverging = &block.statements[index];
        let diverging_srcloc = diverging.srcloc().clone();

        let Some((first, last)) = unreachable_range(cx, block, index, diverging_srcloc.span.end)
        else {
            return;
        };

        // Removing the code after a `return`, `raise` or statement whose branches all end in one
        // leaves a block that still ends correctly, but removing it after any other statement
        // could leave a block without a value, such as after a statement whose condition never
        // finishes but whose branches fall through
        let removable = match diverging {
            Statement::Return(..) | Statement::Raise(..) => true,
            Statement::Control(statement) => statement.fallthroughs == 0,
            _ => false,
        };

        self.reported.push(SrcLoc::new(
            first.source.clone(),
            first.span.start..last.span.end,
        ));

        // This is reported at the first unreachable statement or expression, as in Rust, so that
        // an attribute on it can change the level
        let Some(diagnostic) = cx.report(Lint::UnreachableCode, first, "Unreachable code") else {
            return;
        };

        diagnostic.notes.push(Note::at(
            diverging_srcloc.clone(),
            "Any code after this is never evaluated",
        ));

        // Removing code might not be what was intended, such as if the `return` was left in by
        // mistake, so this isn't applied automatically
        // The range is only valid if the unreachable code starts after the diverging statement,
        // which `unreachable_range` guarantees; check anyway so a suggestion can never invert it
        if removable && diverging_srcloc.span.end <= last.span.end {
            diagnostic.suggestions.push(Suggestion::replace(
                "Remove the unreachable code",
                SrcLoc::new(
                    diverging_srcloc.source,
                    diverging_srcloc.span.end..last.span.end,
                ),
                "",
                Applicability::MaybeIncorrect,
            ));
        }
    }
}

/// Whether evaluating the statement never finishes, so nothing after it is evaluated.
///
/// This includes a `let` whose value never finishes, since a value that may fail is evaluated
/// whenever its let statement is, even if it's never referenced. An `inline let` isn't included,
/// since its value is only evaluated where it's referenced. An `if` statement, `assert` or `if`
/// and `else` chain whose first condition never finishes is included, since that condition is
/// always evaluated.
fn diverges(cx: &mut LintContext<'_>, statement: &Statement) -> bool {
    let hir = match statement {
        Statement::Return(..) | Statement::Raise(..) => return true,
        Statement::Control(statement) => {
            if statement.fallthroughs == 0 {
                return true;
            }

            // The first condition of an `if` and `else` chain is always evaluated
            let Hir::If(condition, ..) = *cx.db().hir(statement.hir) else {
                return false;
            };

            condition
        }
        Statement::If(statement) => statement.condition,
        Statement::Assert(condition, ..) => *condition,
        Statement::Expr(statement) => statement.hir,
        Statement::Let(symbol, _) => match cx.db().symbol(*symbol) {
            Symbol::Binding(binding) if !binding.inline => binding.value.hir,
            Symbol::Binding(_)
            | Symbol::Constant(_)
            | Symbol::Function(_)
            | Symbol::Parameter(_)
            | Symbol::Unresolved
            | Symbol::Module(_)
            | Symbol::Builtin(_) => return false,
        },
        Statement::Debug(..) => return false,
    };

    cx.db().hir_type(hir).is_some_and(|ty| cx.is_never(ty))
}

/// The locations of the first and last statement or expression after the statement at the index.
/// `diverging_end` is the end of that statement: with a syntax error, locations can be out of
/// order, and only code that starts after it is unreachable. The returned locations are ordered,
/// so `first` starts before `last` ends.
fn unreachable_range(
    cx: &LintContext<'_>,
    block: &Block,
    index: usize,
    diverging_end: usize,
) -> Option<(SrcLoc, SrcLoc)> {
    let srclocs: Vec<SrcLoc> = block.statements[index + 1..]
        .iter()
        .map(|statement| statement.srcloc().clone())
        .chain(
            block
                .body
                .and_then(|body| cx.db().hir_srcloc(body).cloned()),
        )
        .filter(|srcloc| srcloc.span.start >= diverging_end)
        .collect();

    let first = srclocs
        .iter()
        .min_by_key(|srcloc| srcloc.span.start)?
        .clone();
    let last = srclocs.iter().max_by_key(|srcloc| srcloc.span.end)?.clone();

    Some((first, last))
}
