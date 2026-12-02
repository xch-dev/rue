//! The documentation of declarations, from their `///` comments, and of the standard library.

use rue_diagnostic::SourceKind;
use rue_hir::{Declaration, Symbol};
use rue_options::CompilerOptions;
use rue_types::Type;

use crate::{Compiler, SyntaxItemKind, test_utils::compile};

#[test]
fn declarations_are_documented() {
    let compiled = compile(
        "/// A function.\nfn main() -> Int {\n    VALUE\n}\n\n/// A constant.\nconst VALUE: Int = 1;\n",
    );

    let documented = compiled
        .ctx
        .syntax_map()
        .items()
        .filter_map(|item| match item.kind {
            SyntaxItemKind::SymbolDeclaration(symbol) => {
                compiled.ctx.documentation(Declaration::Symbol(symbol))
            }
            _ => None,
        })
        .collect::<Vec<_>>();

    assert_eq!(documented, ["A function.", "A constant."]);
}

/// Every item, variant and field in the standard library is documented, so that the language
/// server has something to show for each of them, and a new one isn't added without it.
#[test]
fn std_is_documented() {
    let ctx = Compiler::new(CompilerOptions::default());
    let mut missing = Vec::new();

    for item in ctx.syntax_map().items() {
        let SourceKind::Std(path) = &item.source_kind else {
            continue;
        };

        let (name, documented) = match &item.kind {
            SyntaxItemKind::SymbolDeclaration(symbol) => {
                // Parameters and bindings aren't documented on their own
                if !matches!(
                    ctx.symbol(*symbol),
                    Symbol::Function(_) | Symbol::Constant(_) | Symbol::Module(_)
                ) {
                    continue;
                }

                let declaration = Declaration::Symbol(*symbol);
                (
                    ctx.declaration_name(declaration)
                        .map(|name| name.text().to_string()),
                    ctx.documentation(declaration).is_some(),
                )
            }
            SyntaxItemKind::TypeDeclaration(ty) => {
                // Generic parameters aren't documented on their own
                if matches!(ctx.ty(*ty), Type::Generic(_)) {
                    continue;
                }

                let declaration = Declaration::Type(*ty);
                (
                    ctx.declaration_name(declaration)
                        .map(|name| name.text().to_string()),
                    ctx.documentation(declaration).is_some(),
                )
            }
            SyntaxItemKind::FieldDeclaration(field) => (
                Some(field.name.clone()),
                ctx.field_documentation(field.container, &field.name)
                    .is_some(),
            ),
            _ => continue,
        };

        if !documented {
            missing.push(format!("{path}: {}", name.unwrap_or_default()));
        }
    }

    missing.sort();
    missing.dedup();

    assert!(
        missing.is_empty(),
        "these standard library declarations aren't documented:\n{}",
        missing.join("\n")
    );
}
