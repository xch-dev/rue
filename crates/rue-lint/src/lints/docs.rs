use rue_ast::{AstItem, AstNode, AstSymbolItem, AstTypeItem};
use rue_diagnostic::{Lint, Source};
use rue_parser::{SyntaxNode, SyntaxToken};

use crate::{LintContext, LintInput, srcloc};

pub(crate) const LINTS: &[Lint] = &[Lint::MissingDocs];

/// Reports the items written with `export` that have no documentation (`///` comments), and the
/// fields and variants of exported structs and enums, which are exported with them.
pub(crate) fn check(cx: &mut LintContext<'_>, input: &LintInput<'_>) {
    for &(source, document) in &input.documents {
        for node in document.syntax().descendants() {
            let Some(item) = AstItem::cast(node) else {
                continue;
            };

            let (export, name, kind) = match &item {
                AstItem::SymbolItem(AstSymbolItem::FunctionItem(item)) => {
                    (item.export(), item.name(), "function")
                }
                AstItem::SymbolItem(AstSymbolItem::ConstantItem(item)) => {
                    (item.export(), item.name(), "constant")
                }
                AstItem::SymbolItem(AstSymbolItem::ModuleItem(item)) => {
                    (item.export(), item.name(), "module")
                }
                AstItem::TypeItem(AstTypeItem::StructItem(item)) => {
                    (item.export(), item.name(), "struct")
                }
                AstItem::TypeItem(AstTypeItem::TypeAliasItem(item)) => {
                    (item.export(), item.name(), "type alias")
                }
                AstItem::TypeItem(AstTypeItem::EnumItem(item)) => {
                    (item.export(), item.name(), "enum")
                }
                // An import that's exported re-exports what's documented where it's declared
                AstItem::ImportItem(_) => continue,
            };

            let Some(name) = name.filter(|_| export.is_some()) else {
                continue;
            };

            report(
                cx,
                source,
                item.syntax(),
                &name,
                &format!("Exported {kind} `{}`", name.text()),
            );

            match &item {
                AstItem::TypeItem(AstTypeItem::StructItem(item)) => {
                    for field in item.fields() {
                        if let Some(field_name) = field.name() {
                            let what = format!(
                                "Field `{}` of exported struct `{}`",
                                field_name.text(),
                                name.text()
                            );
                            report(cx, source, field.syntax(), &field_name, &what);
                        }
                    }
                }
                AstItem::TypeItem(AstTypeItem::EnumItem(item)) => {
                    for variant in item.variants() {
                        let Some(variant_name) = variant.name() else {
                            continue;
                        };

                        let path = format!("{}::{}", name.text(), variant_name.text());
                        let what = format!("Exported variant `{path}`");
                        report(cx, source, variant.syntax(), &variant_name, &what);

                        for field in variant.struct_fields() {
                            if let Some(field_name) = field.name() {
                                let what = format!(
                                    "Field `{}` of exported variant `{path}`",
                                    field_name.text()
                                );
                                report(cx, source, field.syntax(), &field_name, &what);
                            }
                        }
                    }
                }
                _ => {}
            }
        }
    }
}

/// Reports the declaration at its name if it has no documentation.
fn report(
    cx: &mut LintContext<'_>,
    source: &Source,
    declaration: &SyntaxNode,
    name: &SyntaxToken,
    what: &str,
) {
    if rue_ast::documentation(declaration).is_some() {
        return;
    }

    cx.report(
        Lint::MissingDocs,
        srcloc(source, name.text_range()),
        format!("{what} has no documentation"),
    );
}
