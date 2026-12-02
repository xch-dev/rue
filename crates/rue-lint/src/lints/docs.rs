use rue_ast::{AstItem, AstNode, AstSymbolItem, AstTypeItem};
use rue_diagnostic::{Lint, Source};
use rue_parser::{SyntaxNode, SyntaxToken};

use crate::{LintContext, LintInput, srcloc};

pub(crate) const LINTS: &[Lint] = &[Lint::MissingDocs];

/// Reports the items written with `export` that have no documentation (`///` comments), and the
/// fields and variants of exported structs and enums, which are exported with them. An exported
/// import re-exports something that's documented where it's declared, and a test is never used by
/// other code, so neither is reported.
pub(crate) fn check(cx: &mut LintContext<'_>, input: &LintInput<'_>) {
    for &(source, document) in &input.documents {
        for node in document.syntax().descendants() {
            let Some(item) = AstItem::cast(node) else {
                continue;
            };

            let (Some(_), Some(name)) = (item.export(), item.name()) else {
                continue;
            };

            let kind = match &item {
                AstItem::SymbolItem(AstSymbolItem::FunctionItem(function)) => {
                    if function.test().is_some() {
                        continue;
                    }
                    "function"
                }
                AstItem::SymbolItem(AstSymbolItem::ConstantItem(_)) => "constant",
                AstItem::SymbolItem(AstSymbolItem::ModuleItem(_)) => "module",
                AstItem::TypeItem(AstTypeItem::StructItem(_)) => "struct",
                AstItem::TypeItem(AstTypeItem::TypeAliasItem(_)) => "type alias",
                AstItem::TypeItem(AstTypeItem::EnumItem(_)) => "enum",
                AstItem::ImportItem(_) => continue,
            };

            report(cx, source, item.syntax(), &name, || {
                format!("Exported {kind} `{}`", name.text())
            });

            match &item {
                AstItem::TypeItem(AstTypeItem::StructItem(item)) => {
                    for field in item.fields() {
                        if let Some(field_name) = field.name() {
                            report(cx, source, field.syntax(), &field_name, || {
                                format!(
                                    "Field `{}` of exported struct `{}`",
                                    field_name.text(),
                                    name.text()
                                )
                            });
                        }
                    }
                }
                AstItem::TypeItem(AstTypeItem::EnumItem(item)) => {
                    for variant in item.variants() {
                        let Some(variant_name) = variant.name() else {
                            continue;
                        };

                        let path = format!("{}::{}", name.text(), variant_name.text());

                        report(cx, source, variant.syntax(), &variant_name, || {
                            format!("Exported variant `{path}`")
                        });

                        for field in variant.struct_fields() {
                            if let Some(field_name) = field.name() {
                                report(cx, source, field.syntax(), &field_name, || {
                                    format!(
                                        "Field `{}` of exported variant `{path}`",
                                        field_name.text()
                                    )
                                });
                            }
                        }
                    }
                }
                _ => {}
            }
        }
    }
}

/// Reports the declaration at its name if it has no documentation, as what `describe` says it is.
fn report(
    cx: &mut LintContext<'_>,
    source: &Source,
    declaration: &SyntaxNode,
    name: &SyntaxToken,
    describe: impl FnOnce() -> String,
) {
    if rue_ast::documentation(declaration).is_some() {
        return;
    }

    cx.report(
        Lint::MissingDocs,
        srcloc(source, name.text_range()),
        format!("{} has no documentation", describe()),
    );
}
