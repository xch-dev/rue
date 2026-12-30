//! The editor's answers as commands, for agents that work through a shell: what's at a position
//! (`rue info`), a name's type (`rue type`), a constant's value (`rue eval`) and a standard
//! library item's documentation (`rue doc`). The answers come from the same code as the language
//! server's hover and go-to-definition (`rue_lsp::query`), so the CLI and the editor agree.

use std::{env, path::Path};

use anyhow::Result;
use clvmr::{Allocator, NodePtr, error::EvalErr, run_program};
use rue_compiler::{Compiler, FileTree, normalize_path};
use rue_diagnostic::{LineCol, Source, SourceKind, closest_matches};
use rue_hir::{Declaration, Symbol};
use rue_lir::DebugDialect;
use rue_lsp::query::{Hovered, Query, Role, hover_declaration};
use rue_options::CompilerOptions;
use serde_json::{Value, json};

use crate::{
    DocArgs, EvalArgs, InfoArgs, LintArgs, LoadedProject, OutputFormat, TargetArgs, TypeArgs,
    diagnostic_error, load_project, run_error, wrong_call,
};

/// Loads the project that `file` is in (or the current directory's), exiting like `rue build` on
/// compile errors.
fn load(
    file: Option<&str>,
    lints: &LintArgs,
    target: TargetArgs,
    format: OutputFormat,
) -> Result<LoadedProject> {
    load_project(file, false, lints, target, format, false, true)
}

/// The file to query: the one given, or the project's `main.rue`, or its first file.
fn file_source(
    tree: &FileTree,
    entrypoint: &Path,
    base_path: &Path,
    file: Option<&str>,
) -> Result<(SourceKind, Source)> {
    let kind = if let Some(file) = file {
        let path = Path::new(file);

        if path.is_dir() {
            return Err(wrong_call(format!(
                "{file} is a directory; give a `.rue` file"
            )));
        }

        normalize_path(path)?
    } else {
        let main = entrypoint.join("main.rue");

        if main.exists() {
            normalize_path(&main)?
        } else {
            tree.all_files()
                .first()
                .map(|file| file.source.kind.clone())
                .ok_or_else(|| wrong_call("the project has no files"))?
        }
    };

    let file = tree
        .find(&kind)
        .ok_or_else(|| wrong_call(format!("{} isn't in the project", kind.display(base_path))))?;

    Ok((kind, file.source.clone()))
}

/// Parses a `<file>:<line>:<col>` position (1-based, columns in characters).
fn parse_position(spec: &str) -> Result<(String, usize, usize)> {
    let mut parts = spec.rsplitn(3, ':');
    let (Some(col), Some(line), Some(file)) = (parts.next(), parts.next(), parts.next()) else {
        return Err(wrong_call(
            "expected `<file>:<line>:<col>`, such as `puzzles/main.rue:3:9`",
        ));
    };

    let parse = |part: &str, what: &str| {
        part.parse::<usize>()
            .map_err(|_| wrong_call(format!("{what} `{part}` isn't a number")))
    };

    let line = parse(line, "line")?;
    let col = parse(col, "column")?;

    if file.is_empty() {
        return Err(wrong_call("the file in `<file>:<line>:<col>` is empty"));
    }

    if line == 0 || col == 0 {
        return Err(wrong_call(
            "line and column are 1-based, so the first is `1:1`",
        ));
    }

    Ok((file.to_string(), line, col))
}

/// One hovered item: its declaration as Rue code, and its documentation if it has any.
struct Item {
    declaration: String,
    documentation: Option<String>,
}

fn hover_items(items: &[Hovered]) -> Vec<Item> {
    items
        .iter()
        .map(|hovered| Item {
            declaration: hover_declaration(&hovered.info),
            documentation: hovered.documentation.clone(),
        })
        .collect()
}

fn items_json(items: &[Item]) -> Value {
    Value::Array(
        items
            .iter()
            .map(|item| {
                let mut object = json!({ "declaration": item.declaration });

                if let Some(documentation) = &item.documentation {
                    object["documentation"] = json!(documentation);
                }

                object
            })
            .collect(),
    )
}

/// A `{"start": [line, col], "end": [line, col]}` range, 1-based, like the JSON diagnostics of
/// `rue build --format json`.
fn range_json(source: &Source, start: usize, end: usize) -> Value {
    let line_col = |offset: usize| {
        let LineCol { line, col } = source.line_col(offset);
        json!([line + 1, col + 1])
    };

    json!({ "start": line_col(start), "end": line_col(end) })
}

fn print_items_human(items: &[Item]) {
    for item in items {
        println!("{}", item.declaration);

        if let Some(documentation) = &item.documentation {
            println!("{documentation}");
        }
    }
}

/// Suggests the closest declaration names, like the diagnostics that name something missing do.
fn unknown_name(name: &str, names: Vec<String>, what: &str) -> anyhow::Error {
    let suggestions = closest_matches(name, names, 3);

    if suggestions.is_empty() {
        wrong_call(format!("no {what} named `{name}`"))
    } else {
        let list = suggestions
            .iter()
            .map(|suggestion| format!("`{suggestion}`"))
            .collect::<Vec<_>>()
            .join(", ");
        wrong_call(format!("no {what} named `{name}`, did you mean {list}?"))
    }
}

/// `rue info <file>:<line>:<col>`: what's at the position.
pub(crate) fn info(args: &InfoArgs) -> Result<()> {
    let (file, line, col) = parse_position(&args.position)?;
    let project = load(Some(&file), &args.lints, args.target, args.format.format)?;
    let LoadedProject {
        entrypoint,
        ctx,
        tree,
        base_path,
        ..
    } = project;

    let (kind, source) = file_source(&tree, &entrypoint, &base_path, Some(&file))?;
    let mut query = Query::new(ctx, tree, source, &entrypoint);

    let offset = query.offset(line, col);

    // A position past the end of a line or the file clamps to the end, so check it round-trips
    let actual = query.line_col(offset);

    if actual.line != line - 1 || actual.col != col - 1 {
        return Err(wrong_call(format!(
            "{} is past the end of {}",
            args.position,
            kind.display(&base_path)
        )));
    }

    let items = hover_items(&query.hover(offset));
    let definitions = query.definitions(offset);

    if items.is_empty() {
        return Err(wrong_call(format!("nothing at {}", args.position)));
    }

    // At a reference the targets are its declarations ("defined at"); at a declaration they're
    // its references ("referenced at"). The role comes from the item at the position, so an
    // unreferenced declaration still says "references", not "definitions"
    let references = query.role_at(offset) != Some(Role::Reference);

    if args.format.format == OutputFormat::Json {
        // JSON paths are relative to where the command runs, so they can be opened, like the
        // diagnostics' `file`
        let cwd = env::current_dir()?;
        let spans_json: Vec<Value> = definitions
            .iter()
            .filter_map(|(kind, span, _)| {
                let source = query.source_of(kind)?;
                Some(json!({
                    "file": kind.display(&cwd),
                    "range": range_json(&source, span.start().into(), span.end().into()),
                }))
            })
            .collect();

        let mut record = json!({
            "type": "info",
            "file": kind.display(&cwd),
            "position": { "line": line, "column": col },
            "items": items_json(&items),
        });
        record[if references {
            "references"
        } else {
            "definitions"
        }] = json!(spans_json);
        println!("{record}");
    } else {
        print_items_human(&items);

        if references && definitions.is_empty() {
            println!("no references");
        } else if !definitions.is_empty() {
            println!(
                "{}:",
                if references {
                    "referenced at"
                } else {
                    "defined at"
                }
            );

            for (kind, span, _) in &definitions {
                if let Some(rendered) = query.render_span(kind, *span, &base_path) {
                    println!("  {rendered}");
                }
            }
        }
    }

    Ok(())
}

/// `rue type <file> <name>`: the type or signature of a declaration in the file, with where each
/// declaration is.
pub(crate) fn type_of(args: &TypeArgs) -> Result<()> {
    let project = load(
        Some(&args.file),
        &args.lints,
        args.target,
        args.format.format,
    )?;
    let LoadedProject {
        entrypoint,
        ctx,
        tree,
        base_path,
        ..
    } = project;

    let (kind, source) = file_source(&tree, &entrypoint, &base_path, Some(&args.file))?;
    let mut query = Query::new(ctx, tree, source, &entrypoint);

    let mut declarations = query.declarations_named(&args.name, |other| *other == kind);

    if declarations.is_empty() {
        let names = query.declaration_names(|other| *other == kind);
        return Err(unknown_name(&args.name, names, "declaration"));
    }

    // Exact names first, so a variant's short name doesn't shadow an item with the exact name
    // (`false` sorts before `true`)
    declarations.sort_by_key(|(declaration, _, _)| !query.is_exact_name(*declaration, &args.name));

    let cwd = env::current_dir()?;
    let mut found: Vec<(String, Option<Value>, Vec<Item>)> = Vec::new();

    for (_, decl_kind, span) in &declarations {
        let items = hover_items(&query.hover(span.start().into()));
        let location = query
            .render_span(decl_kind, *span, &base_path)
            .unwrap_or_default();
        let range = query
            .source_of(decl_kind)
            .map(|source| range_json(&source, span.start().into(), span.end().into()));
        found.push((location, range, items));
    }

    if args.format.format == OutputFormat::Json {
        let items: Vec<Value> = found
            .iter()
            .flat_map(|(location, range, items)| {
                let file = kind.display(&cwd);
                items.iter().map(move |item| {
                    let mut object = json!({
                        "declaration": item.declaration,
                        "file": file,
                        "location": location,
                    });

                    if let Some(range) = range {
                        object["range"] = range.clone();
                    }

                    if let Some(documentation) = &item.documentation {
                        object["documentation"] = json!(documentation);
                    }

                    object
                })
            })
            .collect();

        println!(
            "{}",
            json!({
                "type": "type",
                "file": kind.display(&cwd),
                "name": args.name,
                "items": items,
            })
        );
    } else {
        for (location, _, items) in &found {
            if found.len() > 1 {
                println!("# {location}");
            }

            print_items_human(items);
        }
    }

    Ok(())
}

/// `rue eval <file> <name>`: the value of a constant, as CLVM.
pub(crate) fn eval(args: &EvalArgs) -> Result<()> {
    let mut allocator = Allocator::new();
    let project = load(
        Some(&args.file),
        &args.lints,
        args.target,
        args.format.format,
    )?;
    let LoadedProject {
        entrypoint,
        ctx,
        tree,
        base_path,
        ..
    } = project;

    let (kind, source) = file_source(&tree, &entrypoint, &base_path, Some(&args.file))?;
    let mut query = Query::new(ctx, tree, source, &entrypoint);

    // Find the constant's declaration in the file, like `rue type` does
    let declarations = query.declarations_named(&args.name, |other| *other == kind);

    let constants: Vec<(
        rue_hir::SymbolId,
        rue_types::TypeId,
        SourceKind,
        rowan::TextRange,
    )> = declarations
        .iter()
        .filter_map(|(declaration, kind, span)| match declaration {
            Declaration::Symbol(symbol) => match query.symbol(*symbol) {
                Symbol::Constant(constant) => {
                    Some((*symbol, constant.value.ty, kind.clone(), *span))
                }
                _ => None,
            },
            Declaration::Type(_) => None,
        })
        .collect();

    let Some((symbol, const_ty)) = constants.first().map(|(s, t, _, _)| (*s, *t)) else {
        if declarations.is_empty() {
            // Suggest only the constants, since those are what `eval` accepts
            let const_names = query
                .declaration_names(|other| *other == kind)
                .into_iter()
                .filter(|name| {
                    query
                        .declarations_named(name, |other| *other == kind)
                        .iter()
                        .any(|(declaration, _, _)| {
                            matches!(declaration, Declaration::Symbol(symbol)
                                if matches!(query.symbol(*symbol), Symbol::Constant(_)))
                        })
                })
                .collect();
            return Err(unknown_name(&args.name, const_names, "constant"));
        }

        return Err(wrong_call(format!("`{}` isn't a constant", args.name)));
    };

    // More than one constant with the name (such as one in a module and one at the top level)
    // is ambiguous, so refuse and list where each is
    if constants.len() > 1 {
        let locations = constants
            .iter()
            .filter_map(|(_, _, kind, span)| query.render_span(kind, *span, &base_path))
            .collect::<Vec<_>>()
            .join(", ");
        return Err(wrong_call(format!(
            "`{}` is declared more than once: {locations} (there is no way to choose between them)",
            args.name
        )));
    }

    let export = query
        .compile_symbol(&mut allocator, symbol, &base_path)
        .map_err(|error| diagnostic_error(error, &base_path, args.format.format))?;

    let type_name = query.type_name(const_ty);

    // A constant compiles to the program that returns its value, so run it with an empty
    // solution to get the value itself, like `rue debug` does
    let target = rue_compiler::clvm_target(query.options());
    let dialect = DebugDialect::new(target.flags(), true);
    let output = run_program(
        &mut allocator,
        &dialect,
        export.ptr,
        NodePtr::NIL,
        args.cost.max_cost,
    )
    .map_err(|error| run_error(matches!(error, EvalErr::CostExceeded), error.to_string()))?
    .1;
    let value = rue_clvm::disassemble_value(&allocator, output);

    if args.format.format == OutputFormat::Json {
        let cwd = env::current_dir()?;
        let mut record = json!({
            "type": "eval",
            "file": kind.display(&cwd),
            "name": args.name,
            "value_type": type_name,
            "value": value,
        });

        if args.hex {
            record["value_hex"] = json!(hex::encode(clvmr::serde::node_to_bytes(
                &allocator, output
            )?));
        }

        println!("{record}");
    } else if args.hex {
        println!(
            "{}",
            hex::encode(clvmr::serde::node_to_bytes(&allocator, output)?)
        );
    } else {
        println!("{value}");
    }

    Ok(())
}

/// `rue doc <name>`: the signature and documentation of a standard-library item. The standard
/// library doesn't depend on any project, so this works anywhere, even outside a project or with
/// a broken one.
pub(crate) fn doc(args: &DocArgs) -> Result<()> {
    let mut ctx = Compiler::new(CompilerOptions::default());
    let tree = FileTree::empty(&mut ctx)?;
    let source = rue_compiler::std_source(&SourceKind::Std("prelude.rue".to_string()))
        .ok_or_else(|| wrong_call("the standard library's prelude is missing"))?;
    let mut query = Query::new(ctx, tree, source, Path::new("."));

    // Standard-library items are looked up by their exported name, which for enum variants
    // differs from the declaration's name (`CreateCoin` via `export Condition::*`)
    let exports = query.std_exports();
    let declarations: Vec<(Declaration, SourceKind, rowan::TextRange)> = exports
        .iter()
        .filter(|(name, ..)| name == &args.name)
        .map(|(_, declaration, kind, span)| (*declaration, kind.clone(), *span))
        .collect();

    let mut found: Vec<(SourceKind, Vec<Item>)> = Vec::new();

    if declarations.is_empty() {
        // Builtin functions and types, such as `sha256` and `Int`, aren't declared in a file
        if let Some((declarations, documentation)) = query.builtin(&args.name) {
            found.push((
                SourceKind::Std("<builtin>".to_string()),
                declarations
                    .into_iter()
                    .map(|declaration| Item {
                        declaration,
                        documentation: documentation.clone(),
                    })
                    .collect(),
            ));
        }
    } else {
        for (declaration, kind, span) in declarations {
            // A module has no hover item (its span is the whole file), so document it directly:
            // the module declaration and what it exports
            if let Declaration::Symbol(symbol) = declaration
                && let Symbol::Module(_) = query.symbol(symbol)
            {
                let exports = query
                    .module_exports(symbol)
                    .iter()
                    .map(|name| format!("`{name}`"))
                    .collect::<Vec<_>>()
                    .join(", ");
                found.push((
                    kind,
                    vec![Item {
                        declaration: format!("mod {}", args.name),
                        documentation: Some(format!("Exports: {exports}")),
                    }],
                ));
                continue;
            }

            let Some(source) = query.source_of(&kind) else {
                continue;
            };
            query.set_source(source);
            let items = hover_items(&query.hover(span.start().into()));
            found.push((kind, items));
        }
    }

    if found.is_empty() || found.iter().all(|(_, items)| items.is_empty()) {
        let mut names: Vec<String> = exports.into_iter().map(|(name, ..)| name).collect();
        names.extend(query.builtin_names());
        return Err(unknown_name(&args.name, names, "standard-library item"));
    }

    if args.format.format == OutputFormat::Json {
        let cwd = env::current_dir()?;
        let items: Vec<Value> = found
            .iter()
            .flat_map(|(kind, items)| {
                let source = kind.display(&cwd);
                items.iter().map(move |item| {
                    let mut object = json!({
                        "declaration": item.declaration,
                        "source": source,
                    });

                    if let Some(documentation) = &item.documentation {
                        object["documentation"] = json!(documentation);
                    }

                    object
                })
            })
            .collect();

        println!(
            "{}",
            json!({ "type": "doc", "name": args.name, "items": items })
        );
    } else {
        let base = env::current_dir()?;

        for (kind, items) in &found {
            println!("# {}", kind.display(&base));
            print_items_human(items);
        }
    }

    Ok(())
}
