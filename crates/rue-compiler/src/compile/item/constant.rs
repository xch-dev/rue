use log::debug;
use rue_ast::{AstConstantItem, AstNode};
use rue_hir::{ConstantSymbol, Declaration, Symbol, SymbolId, Value};

use crate::{Compiler, CompletionContext, SyntaxItemKind, compile_expr, compile_type};

pub fn declare_constant(ctx: &mut Compiler, constant: &AstConstantItem, symbol: SymbolId) {
    ctx.add_syntax(
        SyntaxItemKind::CompletionContext(CompletionContext::Item),
        constant.syntax().text_range(),
    );

    ctx.push_declaration(Declaration::Symbol(symbol));

    let ty = if let Some(ty) = constant.ty() {
        compile_type(ctx, &ty)
    } else {
        debug!("Unresolved constant type");
        ctx.unresolved().ty
    };

    // The value is compiled once every signature has been declared (see `compile_constant`)
    let value = ctx.builtins().unresolved.hir;

    let name = constant.name().map(|name| ctx.local_name(&name));

    *ctx.symbol_mut(symbol) = Symbol::Constant(ConstantSymbol {
        name,
        value: Value::new(value, ty),
        inline: constant.inline().is_some(),
    });

    if let Some(name) = constant.name() {
        ctx.declaration_span(Declaration::Symbol(symbol), name.text_range());
        ctx.document(Declaration::Symbol(symbol), constant.syntax());
    }

    ctx.pop_declaration();
}

pub fn compile_constant(ctx: &mut Compiler, constant: &AstConstantItem, symbol: SymbolId) {
    ctx.push_declaration(Declaration::Symbol(symbol));

    let ty = if let Symbol::Constant(ConstantSymbol { value, .. }) = ctx.symbol(symbol) {
        value.ty
    } else {
        unreachable!();
    };

    let resolved_value = if let Some(expr) = constant.value() {
        let value = compile_expr(ctx, &expr, Some(ty));
        ctx.assign_type(expr.syntax(), value.ty, ty);
        value
    } else {
        debug!("Unresolved constant value");
        ctx.unresolved()
    };

    let Symbol::Constant(ConstantSymbol { value, .. }) = ctx.symbol_mut(symbol) else {
        unreachable!();
    };

    *value = resolved_value.with_type(ty);

    ctx.pop_declaration();
}
