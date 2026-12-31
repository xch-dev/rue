use std::{fs, path::Path};

use clvmr::{Allocator, serde::node_from_bytes};
use log::debug;
use rue_ast::{AstFunctionItem, AstNode};
use rue_diagnostic::{DiagnosticKind, SourceKind, SpreadTarget};
use rue_hir::{
    Declaration, FunctionKind, FunctionSymbol, HirId, ParameterSymbol, Symbol, SymbolId, Test,
};
use rue_lexer::string_value;
use rue_parser::{SyntaxKind, SyntaxToken, T};
use rue_types::{FunctionParameter, FunctionType, Type};

use crate::{
    BlockKind, Compiler, CompletionContext, ReturnTarget, SyntaxItemKind, compile_block,
    compile_generic_parameters, compile_type, const_eval::decode_node, create_binding,
};

pub fn declare_function(ctx: &mut Compiler, function: &AstFunctionItem, symbol: SymbolId) {
    ctx.add_syntax(
        SyntaxItemKind::CompletionContext(CompletionContext::Item),
        function.syntax().text_range(),
    );

    if function.test().is_some() {
        let path = ctx.source().kind.clone();

        ctx.add_test(Test {
            name: function.name().map(|name| name.text().to_string()),
            path,
            symbol,
        });
    }

    ctx.push_declaration(Declaration::Symbol(symbol));

    let scope = ctx.alloc_child_scope();

    let vars = if let Some(generic_parameters) = function.generic_parameters() {
        compile_generic_parameters(ctx, scope, &generic_parameters)
    } else {
        vec![]
    };

    let range = function.syntax().text_range();
    ctx.push_scope(scope, range.start());

    let return_type = if let Some(return_type) = function.return_type() {
        compile_type(ctx, &return_type)
    } else {
        ctx.builtins().nil.ty
    };

    let mut parameters = Vec::new();
    let mut param_types = Vec::new();
    let mut nil_terminated = true;

    let len = function.parameters().count();

    // `#[curried]` marks the parameters whose values are fixed when the coin is created, so it's
    // only meaningful on an entrypoint: a `main` function at the top level of a file, or an
    // exported function, with a body. An export is accepted in any file, since the main file of
    // a project can re-export it and build it as the program (see
    // `FileTree::solution_entrypoints`); on a function that isn't built as an entrypoint the
    // marker is inert. Every other parameter of an entrypoint is chosen by whoever provides the
    // solution. The marker is recorded on the parameter's symbol and never changes the compiled
    // program.
    let is_entrypoint = function.source_path().is_none()
        && function.test().is_none()
        && (function.export().is_some()
            || (function
                .syntax()
                .parent()
                .is_some_and(|parent| parent.kind() == SyntaxKind::Document)
                && function.name().is_some_and(|name| name.text() == "main")));

    // Currying fills the parameter list from the left, so the marked parameters must be a prefix
    // of the list; a marked spread parameter would claim the solution is fixed too
    let mut seen_unmarked = false;

    for (i, parameter) in function.parameters().enumerate() {
        let is_spread = if let Some(spread) = parameter.spread() {
            if i == len - 1 {
                true
            } else {
                ctx.diagnostic(
                    &spread,
                    DiagnosticKind::NonFinalSpread(SpreadTarget::Parameter),
                );
                false
            }
        } else {
            false
        };

        if is_spread {
            nil_terminated = false;
        }

        let symbol = ctx.alloc_symbol(Symbol::Unresolved);

        ctx.push_declaration(Declaration::Symbol(symbol));

        let ty = if let Some(ty) = parameter.ty() {
            compile_type(ctx, &ty)
        } else {
            debug!("Unresolved function parameter type");
            ctx.unresolved().ty
        };

        let mut curried = false;
        let mut has_curried_attribute = false;
        for attribute in parameter.attributes() {
            // Only `#[curried]` is valid on a parameter; other attributes are reported as
            // misplaced where lint attributes are collected
            let Some(name) = attribute.name() else {
                continue;
            };
            if attribute.is_inner() || name.text() != "curried" {
                continue;
            }
            has_curried_attribute = true;
            // `#[curried()]` with empty parentheses is an error too, so check for the `(` itself
            let has_arguments = attribute
                .syntax()
                .children_with_tokens()
                .filter_map(rowan::NodeOrToken::into_token)
                .any(|token| token.kind() == T!['(']);
            if has_arguments {
                ctx.diagnostic(
                    attribute.syntax(),
                    DiagnosticKind::CurriedAttributeArguments,
                );
            } else if !is_entrypoint {
                ctx.diagnostic(attribute.syntax(), DiagnosticKind::MisplacedCurried);
            } else if parameter.spread().is_some() {
                // A spread parameter in any position: the solution is always part of the rest
                ctx.diagnostic(attribute.syntax(), DiagnosticKind::CurriedSpreadParameter);
            } else if seen_unmarked {
                ctx.diagnostic(attribute.syntax(), DiagnosticKind::CurriedAfterSolution);
            } else {
                curried = true;
            }
        }
        // A parameter with a (possibly malformed) `#[curried]` still counts as marked, so a
        // later marker isn't told it follows an unmarked one
        seen_unmarked |= !has_curried_attribute;

        *ctx.symbol_mut(symbol) = Symbol::Parameter(ParameterSymbol {
            name: None,
            ty,
            curried,
        });

        let name = parameter
            .binding()
            .map_or(String::new(), |binding| binding.syntax().text().to_string());

        param_types.push(FunctionParameter::new(name, ty));
        parameters.push(symbol);

        ctx.pop_declaration();
    }

    ctx.pop_scope(range.end());

    // The body is compiled once every signature has been declared (see `compile_function`)
    let body = ctx.builtins().unresolved.hir;

    let ty = ctx.alloc_type(Type::Function(FunctionType {
        generics: vars.clone(),
        params: param_types,
        nil_terminated,
        ret: return_type,
    }));

    if function.source_path().is_some() {
        for &parameter in &parameters {
            ctx.reference(Declaration::Symbol(parameter), None);
        }
    }

    let name = function.name().map(|name| ctx.local_name(&name));

    *ctx.symbol_mut(symbol) = Symbol::Function(FunctionSymbol {
        name,
        ty,
        scope,
        vars,
        parameters,
        nil_terminated,
        return_type,
        body,
        kind: if function.inline().is_some() {
            FunctionKind::Inline
        } else if function.source_path().is_some() {
            FunctionKind::External
        } else if function.extern_kw().is_some() {
            FunctionKind::Sequential
        } else {
            FunctionKind::BinaryTree
        },
    });

    if let Some(name) = function.name() {
        ctx.declaration_span(Declaration::Symbol(symbol), name.text_range());
        ctx.document(Declaration::Symbol(symbol), function.syntax());
    }

    ctx.pop_declaration();
}

pub fn compile_function(ctx: &mut Compiler, function: &AstFunctionItem, symbol: SymbolId) {
    ctx.push_declaration(Declaration::Symbol(symbol));

    let Symbol::Function(FunctionSymbol {
        scope,
        parameters,
        return_type,
        ..
    }) = ctx.symbol(symbol).clone()
    else {
        unreachable!();
    };

    let range = function.syntax().text_range();
    ctx.push_scope(scope, range.start());

    for (parameter, symbol) in function.parameters().zip(parameters) {
        ctx.push_declaration(Declaration::Symbol(symbol));

        if let Some(binding) = parameter.binding() {
            create_binding(ctx, symbol, &binding);
        }

        ctx.pop_declaration();
    }

    let resolved_body = if let Some(source_path) = function.source_path() {
        compile_external_function(ctx, &source_path)
    } else if let Some(body) = function.body() {
        ctx.push_return_target(Some(ReturnTarget {
            expected_type: Some(return_type),
            types: Vec::new(),
        }));
        let value = compile_block(
            ctx,
            &body,
            BlockKind::Body,
            Some(return_type),
            function.return_type().is_some(),
        );
        ctx.pop_return_target();
        ctx.assign_type(body.syntax(), value.ty, return_type);
        value.hir
    } else {
        debug!("Unresolved function body");
        ctx.unresolved().hir
    };

    ctx.pop_scope(range.end());

    let Symbol::Function(FunctionSymbol { body, .. }) = ctx.symbol_mut(symbol) else {
        unreachable!();
    };

    *body = resolved_body;

    ctx.pop_declaration();
}

fn compile_external_function(ctx: &mut Compiler, source_path: &SyntaxToken) -> HirId {
    let path_text = string_value(source_path.text());
    let relative_path = Path::new(&path_text);

    if relative_path.is_absolute() {
        ctx.diagnostic(source_path, DiagnosticKind::AbsoluteExternalPath);
        return ctx.unresolved().hir;
    }

    if relative_path
        .extension()
        .is_none_or(|extension| extension != "hex")
    {
        ctx.diagnostic(source_path, DiagnosticKind::InvalidExternalExtension);
        return ctx.unresolved().hir;
    }

    let SourceKind::File(source_file) = &ctx.source().kind else {
        ctx.diagnostic(source_path, DiagnosticKind::ExternalFromNonFileSource);
        return ctx.unresolved().hir;
    };
    let Some(parent) = Path::new(source_file).parent() else {
        ctx.diagnostic(source_path, DiagnosticKind::ExternalFromNonFileSource);
        return ctx.unresolved().hir;
    };
    let unresolved_path = parent.join(relative_path);
    let resolved_path = match unresolved_path.canonicalize() {
        Ok(path) => path,
        Err(error) => {
            ctx.diagnostic(
                source_path,
                DiagnosticKind::ExternalFileRead(format!("{path_text}: {error}")),
            );
            return ctx.unresolved().hir;
        }
    };

    let (bytes, should_cache) = if let Some(bytes) = ctx.external_program(&resolved_path) {
        (bytes.to_vec(), false)
    } else {
        let contents = match fs::read_to_string(&resolved_path) {
            Ok(contents) => contents,
            Err(error) => {
                ctx.diagnostic(
                    source_path,
                    DiagnosticKind::ExternalFileRead(format!("{path_text}: {error}")),
                );
                return ctx.unresolved().hir;
            }
        };
        let hex = contents
            .chars()
            .filter(|character| !character.is_ascii_whitespace())
            .collect::<String>();
        let bytes = match hex::decode(hex) {
            Ok(bytes) => bytes,
            Err(error) => {
                ctx.diagnostic(
                    source_path,
                    DiagnosticKind::InvalidExternalHex(error.to_string()),
                );
                return ctx.unresolved().hir;
            }
        };
        (bytes, true)
    };

    let mut allocator = Allocator::new();
    let program = match node_from_bytes(&mut allocator, &bytes) {
        Ok(program) => program,
        Err(error) => {
            ctx.diagnostic(
                source_path,
                DiagnosticKind::InvalidExternalClvm(error.to_string()),
            );
            return ctx.unresolved().hir;
        }
    };
    if should_cache {
        ctx.cache_external_program(resolved_path, bytes);
    }
    let hir = decode_node(ctx, &allocator, program);
    ctx.alloc_hir(hir)
}
