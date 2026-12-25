use log::debug;
use rue_ast::{AstNode, AstStructBinding};
use rue_diagnostic::{DiagnosticKind, MAX_CANDIDATES, SpreadTarget, closest_matches};
use rue_hir::{BindingSymbol, Declaration, Hir, Symbol, SymbolId, SymbolPath, Value};

use crate::{
    Compiler, CompletionContext, Field, FieldResult, SyntaxField, SyntaxItemKind, compile_field,
    create_binding, create_binding_for_identifier, field_container, field_name_candidates,
};

pub fn create_struct_binding(
    ctx: &mut Compiler,
    symbol: SymbolId,
    struct_binding: &AstStructBinding,
) {
    let ty = ctx.symbol_type(symbol);
    let reference = Value::new(ctx.alloc_hir(Hir::Reference(symbol)), ty)
        .with_reference(SymbolPath::new(symbol, vec![]));

    let container = field_container(ctx, ty);
    let mut specified_fields = Vec::new();
    // Every field written in the pattern, so that an unknown one isn't suggested a field that's
    // already bound, earlier or later
    let written_fields: Vec<String> = struct_binding
        .fields()
        .filter(|field| field.spread().is_none())
        .filter_map(|field| field.name().map(|name| name.text().to_string()))
        .collect();

    let len = struct_binding.fields().count();

    for (i, field) in struct_binding.fields().enumerate() {
        let Some(name) = field.name() else {
            continue;
        };

        if let Some(spread) = field.spread() {
            if i != len - 1 {
                ctx.diagnostic(&spread, DiagnosticKind::NonFinalSpread(SpreadTarget::Field));
            }

            let binding_symbol = ctx.alloc_symbol(Symbol::Binding(BindingSymbol {
                name: None,
                value: reference.clone(),
                inline: true,
            }));

            ctx.push_declaration(Declaration::Symbol(binding_symbol));

            ctx.reference(Declaration::Symbol(symbol), None);

            create_binding_for_identifier(ctx, binding_symbol, &name);

            ctx.pop_declaration();

            continue;
        }

        specified_fields.push(name.text().to_string());

        let value = match compile_field(ctx, reference.clone(), &Field::Named(name.text())) {
            FieldResult::Value(value) => value,
            FieldResult::Unknown => {
                debug!("Unresolved field access due to unknown field");
                let type_name = ctx.type_name(reference.ty);
                let candidates = closest_matches(
                    name.text(),
                    field_name_candidates(ctx, reference.ty)
                        .into_iter()
                        .filter(|field| !written_fields.contains(field)),
                    MAX_CANDIDATES,
                );
                ctx.diagnostic(
                    &name,
                    DiagnosticKind::UnknownField(name.text().to_string(), type_name),
                )
                .candidates = candidates;
                ctx.unresolved()
            }
            FieldResult::Error => {
                debug!("Unresolved field access due to missing field in underlying struct type");
                let type_name = ctx.type_name(reference.ty);
                ctx.diagnostic(
                    &name,
                    DiagnosticKind::MissingField(name.text().to_string(), type_name),
                );
                ctx.unresolved()
            }
        };

        let field_type = value.ty;

        let binding_symbol = ctx.alloc_symbol(Symbol::Binding(BindingSymbol {
            name: None,
            value,
            inline: true,
        }));

        ctx.push_declaration(Declaration::Symbol(binding_symbol));

        ctx.reference(Declaration::Symbol(symbol), None);

        if let Some(binding) = field.binding() {
            create_binding(ctx, binding_symbol, &binding);
        } else {
            create_binding_for_identifier(ctx, binding_symbol, &name);
        }

        // Without a binding of its own, the name is the field and the binding that's declared for
        // it. The binding is recorded first, so that it's what navigation is about
        ctx.add_syntax(
            SyntaxItemKind::FieldReference(SyntaxField {
                name: name.text().to_string(),
                container,
                ty: field_type,
            }),
            name.text_range(),
        );

        ctx.pop_declaration();
    }

    ctx.add_syntax(
        SyntaxItemKind::CompletionContext(CompletionContext::StructFields {
            ty,
            specified_fields: Some(specified_fields),
        }),
        struct_binding.syntax().text_range(),
    );
}
