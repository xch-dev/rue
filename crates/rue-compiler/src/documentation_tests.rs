//! The documentation of declarations, from their `///` comments, and of the standard library.

use rue_diagnostic::SourceKind;
use rue_hir::{Declaration, Symbol};
use rue_options::CompilerOptions;
use rue_types::Type;

use crate::{Compiler, SyntaxItemKind, test_utils::compile};

/// The documentation of the declaration or field with the name in the source, or `None` if it
/// has none. Panics if nothing with the name is declared.
fn documentation_of(source: &str, name: &str) -> Option<String> {
    let compiled = compile(source);
    let ctx = &compiled.ctx;
    let mut found = false;
    let mut documentation = None;

    for item in ctx.syntax_map().items() {
        let (item_name, item_documentation) = match &item.kind {
            SyntaxItemKind::SymbolDeclaration(symbol) => {
                let declaration = Declaration::Symbol(*symbol);
                (
                    ctx.declaration_name(declaration)
                        .map(|name| name.text().to_string()),
                    ctx.documentation(declaration),
                )
            }
            SyntaxItemKind::TypeDeclaration(ty) => {
                let declaration = Declaration::Type(*ty);
                (
                    ctx.declaration_name(declaration)
                        .map(|name| name.text().to_string()),
                    ctx.documentation(declaration),
                )
            }
            SyntaxItemKind::FieldDeclaration(field) => (
                Some(field.name.clone()),
                ctx.field_documentation(field.container, &field.name),
            ),
            _ => continue,
        };

        if item_name.as_deref() == Some(name) {
            found = true;
            documentation = documentation.or(item_documentation.map(str::to_string));
        }
    }

    assert!(found, "`{name}` isn't declared");
    documentation
}

#[test]
fn each_kind_of_declaration_is_documented() {
    let source = "/// A function.\nfn main() -> Int {\n    VALUE\n}\n\n/// A constant.\nconst VALUE: Int = 1;\n\n/// An alias.\ntype Amount = Int;\n\n/// A struct.\nstruct Point {\n    /// A field.\n    x: Int,\n}\n\n/// An enum.\nenum Shape {\n    /// A variant.\n    Circle {\n        /// A variant's field.\n        radius: Int,\n    },\n}\n\n/// A module.\nmod helpers {}\n";

    for (name, expected) in [
        ("main", "A function."),
        ("VALUE", "A constant."),
        ("Amount", "An alias."),
        ("Point", "A struct."),
        ("x", "A field."),
        ("Shape", "An enum."),
        ("Shape::Circle", "A variant."),
        ("radius", "A variant's field."),
        ("helpers", "A module."),
    ] {
        assert_eq!(
            documentation_of(source, name).as_deref(),
            Some(expected),
            "{name}"
        );
    }
}

/// Each of the rules for which comments are the documentation of a declaration, with a `///` that
/// a broken rule would wrongly include or leave out.
#[test]
fn documentation_rules() {
    for (source, expected) in [
        // Directly above, and with modifiers
        ("/// Doc.\nfn f() {}\n", Some("Doc.")),
        ("/// Doc.\nexport inline fn f() {}\n", Some("Doc.")),
        // The space after each `///` is removed, but not the rest of the indentation, and an empty
        // line separates paragraphs
        (
            "/// First,\n///   indented.\n///\n/// Second.\nfn f() {}\n",
            Some("First,\n  indented.\n\nSecond."),
        ),
        // Windows line endings
        (
            "/// Doc.\r\n/// More.\r\nfn f() {}\r\n",
            Some("Doc.\nMore."),
        ),
        // Above the attributes, between them and after them
        (
            "/// Above.\n#[allow(unused_function)]\n/// Between.\n#[allow(unused_function)]\n/// After.\nfn f() {}\n",
            Some("Above.\nBetween.\nAfter."),
        ),
        // A blank line ends the documentation, including one between an attribute and the item
        ("/// Too far.\n\nfn f() {}\n", None),
        ("/// Kept.\n\n/// Doc.\nfn f() {}\n", Some("Doc.")),
        (
            "/// Too far.\n#[allow(unused_function)]\n\nfn f() {}\n",
            None,
        ),
        // So do other comments, which aren't documentation
        ("/// Too far.\n// Plain.\nfn f() {}\n", None),
        ("/// Too far.\n/* Block. */\nfn f() {}\n", None),
        ("/// Too far.\n//// Four slashes.\nfn f() {}\n", None),
        ("//// Four slashes.\nfn f() {}\n", None),
        // A `///` at the end of a line of code doesn't document what's on the next line
        ("const A: Int = 1; /// Not this.\nfn f() {}\n", None),
        // Empty `///` lines on their own aren't documentation
        ("///\n///\nfn f() {}\n", None),
    ] {
        assert_eq!(
            documentation_of(source, "f").as_deref(),
            expected,
            "{source:?}"
        );
    }
}

#[test]
fn field_documentation_rules() {
    let source = "struct Point { /// Not this.\n    x: Int, /// Not this either.\n    y: Int,\n    /// Doc.\n    z: Int,\n}\n";

    assert_eq!(documentation_of(source, "x"), None);
    assert_eq!(documentation_of(source, "y"), None);
    assert_eq!(documentation_of(source, "z").as_deref(), Some("Doc."));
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
