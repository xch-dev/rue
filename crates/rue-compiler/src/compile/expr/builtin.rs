use std::collections::HashMap;

use log::debug;
use rowan::TextRange;
use rue_ast::{AstExpr, AstFunctionCallExpr, AstListItem, AstNode};
use rue_diagnostic::{Applicability, DiagnosticKind, Edit, SpreadTarget, Suggestion};
use rue_hir::{BinaryOp, Builtin, Hir, HirId, UnaryOp, Value};
use rue_lir::ClvmOp;
use rue_parser::{SyntaxKind, SyntaxToken};
use rue_types::{Pair, Type, TypeId, Union, substitute_with_mappings};

use super::call_inference::list_of;
use crate::{Compiler, compile_expr, trimmed_range};

/// Builtins don't have a function type, since some of them accept more than one shape of
/// arguments, so each one checks its own arguments here.
pub(crate) fn compile_builtin(
    ctx: &mut Compiler,
    call: &AstFunctionCallExpr,
    builtin: Builtin,
) -> Value {
    let call = BuiltinCall::new(ctx, call, builtin);
    let types = ctx.builtins().types;

    // Mainnet disables `modpow`, and doesn't know `keccak256` outside of the softfork guard or
    // `sha256tree` at all, until hard fork 2. They're rejected wherever they're written, and their
    // arguments are still checked, so that every error is reported at once.
    if matches!(
        builtin,
        Builtin::Modpow | Builtin::Keccak256 { .. } | Builtin::Sha256Tree
    ) && !ctx.options().hard_fork_2
    {
        let node = call
            .ast
            .expr()
            .map_or_else(|| call.ast.syntax().clone(), |expr| expr.syntax().clone());
        let kind = if matches!(builtin, Builtin::Keccak256 { .. }) {
            DiagnosticKind::KeccakRequiresHardFork2(builtin.to_string())
        } else {
            DiagnosticKind::RequiresHardFork2(builtin.to_string())
        };
        ctx.diagnostic(&node, kind);
    }

    match builtin {
        Builtin::Sha256 { inline } => call.hash(
            ctx,
            inline,
            [UnaryOp::Sha256, UnaryOp::Sha256Inline],
            ClvmOp::Sha256,
        ),
        Builtin::Keccak256 { inline } => call.hash(
            ctx,
            inline,
            [UnaryOp::Keccak256, UnaryOp::Keccak256Inline],
            ClvmOp::Keccak256,
        ),
        Builtin::Sha256Tree => call.fixed(ctx, [types.permissive_any], types.bytes32, |[value]| {
            Hir::Unary(UnaryOp::Sha256Tree, value)
        }),
        Builtin::Concat => call.list_op(ctx, ClvmOp::Concat, types.bytes),
        Builtin::Sum => call.list_op(ctx, ClvmOp::Add, types.int),
        Builtin::Difference => call.list_op(ctx, ClvmOp::Sub, types.int),
        Builtin::Product => call.list_op(ctx, ClvmOp::Mul, types.int),
        Builtin::Any => call.list_op(ctx, ClvmOp::Any, types.bool),
        Builtin::All => call.list_op(ctx, ClvmOp::All, types.bool),
        Builtin::G1Sum => call.list_op(ctx, ClvmOp::G1Add, types.public_key),
        Builtin::G1Difference => call.list_op(ctx, ClvmOp::G1Subtract, types.public_key),
        Builtin::G2Sum => call.list_op(ctx, ClvmOp::G2Add, types.signature),
        Builtin::G2Difference => call.list_op(ctx, ClvmOp::G2Subtract, types.signature),
        Builtin::CoinId => call.fixed(
            ctx,
            [types.bytes, types.bytes, types.int],
            types.bytes32,
            |[parent, puzzle_hash, amount]| Hir::CoinId(parent, puzzle_hash, amount),
        ),
        Builtin::Divmod => {
            let pair = ctx.alloc_type(Type::Pair(Pair::new(types.int, types.int)));
            call.fixed(ctx, [types.int, types.int], pair, |[left, right]| {
                Hir::Binary(BinaryOp::Divmod, left, right)
            })
        }
        Builtin::Modpow => call.fixed(
            ctx,
            [types.int, types.int, types.int],
            types.int,
            |[base, exponent, modulus]| Hir::Modpow(base, exponent, modulus),
        ),
        Builtin::PubkeyForExp => {
            // The exponent is interpreted as a signed integer and reduced modulo the group
            // order, so both integers and 32 byte secret keys are accepted.
            let exponent = ctx.alloc_type(Type::Union(Union::new(vec![types.int, types.bytes32])));
            call.fixed(ctx, [exponent], types.public_key, |[exponent]| {
                Hir::Unary(UnaryOp::PubkeyForExp, exponent)
            })
        }
        Builtin::G1Map => call.map_to_curve(ctx, Hir::G1Map, types.public_key),
        Builtin::G2Map => call.map_to_curve(ctx, Hir::G2Map, types.signature),
        Builtin::BlsPairingIdentity => {
            let hir = if call.spread.is_some() {
                call.expect_count(ctx, 1);
                let pairs = alternating_list_of(ctx, types.public_key, types.signature);
                call.check_arg(ctx, 0, pairs)
                    .map(|pairs| ctx.alloc_hir(Hir::ClvmOp(ClvmOp::BlsPairingIdentity, pairs)))
            } else {
                if !call.args.len().is_multiple_of(2) {
                    call.report(ctx, DiagnosticKind::ExpectedEvenArguments);
                }

                let args = (0..call.args.len())
                    .map(|i| {
                        let ty = if i % 2 == 0 {
                            types.public_key
                        } else {
                            types.signature
                        };
                        call.check(ctx, i, ty)
                    })
                    .collect();

                Some(ctx.alloc_hir(Hir::BlsPairingIdentity(args)))
            };

            value_or_unresolved(ctx, hir, types.nil)
        }
        Builtin::BlsVerify => {
            let hir = if call.spread.is_some() {
                call.expect_count(ctx, 2);
                let pairs = alternating_list_of(ctx, types.public_key, types.bytes);

                (call.args.len() == 2).then(|| {
                    let signature = call.check(ctx, 0, types.signature);
                    let pairs = call.check(ctx, 1, pairs);
                    let args = ctx.alloc_hir(Hir::Pair(signature, pairs));
                    ctx.alloc_hir(Hir::ClvmOp(ClvmOp::BlsVerify, args))
                })
            } else {
                if call.args.len() % 2 != 1 {
                    call.report(ctx, DiagnosticKind::ExpectedOneArgumentEvenAdditional);
                }

                let args: Vec<HirId> = (0..call.args.len())
                    .map(|i| {
                        let ty = if i == 0 {
                            types.signature
                        } else if i % 2 == 1 {
                            types.public_key
                        } else {
                            types.bytes
                        };
                        call.check(ctx, i, ty)
                    })
                    .collect();

                args.split_first().map(|(signature, pairs)| {
                    ctx.alloc_hir(Hir::BlsVerify(*signature, pairs.to_vec()))
                })
            };

            value_or_unresolved(ctx, hir, types.nil)
        }
        Builtin::Secp256K1Verify => call.fixed(
            ctx,
            [types.k1_public_key, types.bytes32, types.k1_signature],
            types.nil,
            |[public_key, message, signature]| Hir::Secp256K1Verify(public_key, message, signature),
        ),
        Builtin::Keccak256Verify => call.fixed(
            ctx,
            [types.bytes, types.bytes32],
            types.nil,
            |[value, hash]| Hir::Keccak256Verify(value, hash),
        ),
        Builtin::Secp256R1Verify => call.fixed(
            ctx,
            [types.r1_public_key, types.bytes32, types.r1_signature],
            types.nil,
            |[public_key, message, signature]| Hir::Secp256R1Verify(public_key, message, signature),
        ),
    }
}

/// The compiled arguments of a builtin call, before they're checked against the builtin's
/// parameters.
struct BuiltinCall<'a> {
    ast: &'a AstFunctionCallExpr,
    builtin: Builtin,
    args: Vec<(Value, AstExpr)>,
    /// The spread operator on the last argument, if there is one.
    spread: Option<SyntaxToken>,
}

impl<'a> BuiltinCall<'a> {
    fn new(ctx: &mut Compiler, call: &'a AstFunctionCallExpr, builtin: Builtin) -> Self {
        let mut args = Vec::new();
        let mut spread = None;

        let len = call.args().count();

        for (i, arg) in call.args().enumerate() {
            let Some(expr) = arg.expr() else {
                debug!("Unresolved builtin argument");
                continue;
            };

            if let Some(op) = arg.spread() {
                if i == len - 1 {
                    spread = Some(op);
                } else {
                    ctx.diagnostic(&op, DiagnosticKind::NonFinalSpread(SpreadTarget::Argument));
                }
            }

            let value = compile_expr(ctx, &expr, None);

            args.push((value, expr));
        }

        Self {
            ast: call,
            builtin,
            args,
            spread,
        }
    }

    /// Reports a diagnostic on the whole call.
    fn report(&self, ctx: &mut Compiler, kind: DiagnosticKind) {
        ctx.diagnostic(self.ast.syntax(), kind);
    }

    fn expect_count(&self, ctx: &mut Compiler, count: usize) {
        if self.args.len() != count {
            self.report(
                ctx,
                DiagnosticKind::ExpectedArguments(count, self.args.len()),
            );
        }
    }

    fn expect_between(&self, ctx: &mut Compiler, min: usize, max: usize) {
        if !(min..=max).contains(&self.args.len()) {
            self.report(
                ctx,
                DiagnosticKind::ExpectedArgumentsBetween(min, max, self.args.len()),
            );
        }
    }

    fn reject_spread(&self, ctx: &mut Compiler) {
        if let Some(spread) = &self.spread {
            ctx.diagnostic(spread, DiagnosticKind::InvalidSpreadBuiltin);
        }
    }

    /// Checks the argument at `index`, which must exist, against `ty`.
    fn check(&self, ctx: &mut Compiler, index: usize, ty: TypeId) -> HirId {
        let (value, expr) = &self.args[index];
        ctx.assign_type(expr.syntax(), value.ty, ty);
        value.hir
    }

    /// Checks the argument at `index` against `ty`, if it was passed.
    fn check_arg(&self, ctx: &mut Compiler, index: usize, ty: TypeId) -> Option<HirId> {
        (index < self.args.len()).then(|| self.check(ctx, index, ty))
    }

    /// Checks the argument at `index` against `ty`, or stands in a placeholder if it's missing.
    fn arg_or_unresolved(&self, ctx: &mut Compiler, index: usize, ty: TypeId) -> HirId {
        self.check_arg(ctx, index, ty)
            .unwrap_or_else(|| ctx.unresolved().hir)
    }

    /// Compiles a call with exactly one argument per parameter and no spread. The arguments are
    /// only checked if there are the right number of them.
    fn fixed<const N: usize>(
        &self,
        ctx: &mut Compiler,
        params: [TypeId; N],
        ret: TypeId,
        hir: impl FnOnce([HirId; N]) -> Hir,
    ) -> Value {
        self.expect_count(ctx, N);
        self.reject_spread(ctx);

        let hir = if self.args.len() == N {
            let args = std::array::from_fn(|i| self.check(ctx, i, params[i]));
            ctx.alloc_hir(hir(args))
        } else {
            ctx.unresolved().hir
        };

        Value::new(hir, ret)
    }

    /// `sha256` and `keccak256` hash one value, or the concatenation of a spread list of values.
    /// Only the spread form needs the CLVM operator, since the value is otherwise already one
    /// atom.
    fn hash(
        &self,
        ctx: &mut Compiler,
        inline: bool,
        [op, inline_op]: [UnaryOp; 2],
        spread_op: ClvmOp,
    ) -> Value {
        let types = ctx.builtins().types;

        self.expect_count(ctx, 1);

        let ty = if let Some(spread) = &self.spread {
            if inline {
                ctx.diagnostic(spread, DiagnosticKind::InvalidSpreadBuiltin);
            }
            list_of(ctx, types.bytes)
        } else {
            types.bytes
        };

        let value = self.arg_or_unresolved(ctx, 0, ty);

        let hir = match (self.spread.is_some(), inline) {
            (true, _) => Hir::ClvmOp(spread_op, value),
            (false, true) => Hir::Unary(inline_op, value),
            (false, false) => Hir::Unary(op, value),
        };

        Value::new(ctx.alloc_hir(hir), types.bytes32)
    }

    /// A builtin that applies `op` to a single list of `item` values. Its argument is the list
    /// itself, so spreading it would only be a second way to write the same call.
    fn list_op(&self, ctx: &mut Compiler, op: ClvmOp, item: TypeId) -> Value {
        let list = list_of(ctx, item);

        let value = if let Some(spread) = &self.spread {
            self.spread_list_error(ctx, spread);

            // The arguments are checked as they would be in the list that the suggestion puts
            // them in, so that their errors are reported along with this one
            for (value, expr) in &self.args {
                let spread = expr
                    .syntax()
                    .parent()
                    .and_then(AstListItem::cast)
                    .is_some_and(|arg| arg.spread().is_some());
                let ty = if spread { list } else { item };
                ctx.assign_type(expr.syntax(), value.ty, ty);
            }

            match self.args.as_slice() {
                [(value, _)] => value.hir,
                _ => ctx.unresolved().hir,
            }
        } else {
            self.expect_count(ctx, 1);
            self.arg_or_unresolved(ctx, 0, list)
        };

        Value::new(ctx.alloc_hir(Hir::ClvmOp(op, value)), item)
    }

    /// Reports a spread argument of a builtin that takes a list, with a suggestion that passes
    /// the list instead: `sum(...values)` becomes `sum(values)`, and `sum(first, ...rest)`
    /// becomes `sum([first, ...rest])`.
    fn spread_list_error(&self, ctx: &mut Compiler, spread: &SyntaxToken) {
        let args: Vec<_> = self.ast.args().collect();

        let suggestion = match args.as_slice() {
            [_] => {
                // The whitespace after the `...` goes with it, but not a comment
                let end = spread
                    .next_token()
                    .filter(|token| token.kind() == SyntaxKind::Whitespace)
                    .map_or(spread.text_range().end(), |token| token.text_range().end());
                let srcloc = ctx.srcloc(&TextRange::new(spread.text_range().start(), end));
                Some(Suggestion::replace(
                    "Remove the `...`",
                    srcloc,
                    "",
                    Applicability::MachineApplicable,
                ))
            }
            // Only the last item of a list can be spread too, so there's no fix if another
            // argument is
            [first, init @ .., last]
                if [first]
                    .into_iter()
                    .chain(init)
                    .all(|arg| arg.spread().is_none() && arg.expr().is_some()) =>
            {
                let open = ctx.srcloc(&TextRange::empty(trimmed_range(first.syntax()).start()));
                let close = ctx.srcloc(&TextRange::empty(trimmed_range(last.syntax()).end()));
                Some(Suggestion::new(
                    "Put the arguments in a list",
                    vec![Edit::new(open, "["), Edit::new(close, "]")],
                    Applicability::MachineApplicable,
                ))
            }
            _ => None,
        };

        let kind = DiagnosticKind::SpreadListBuiltin(self.builtin.to_string());
        ctx.diagnostic(spread, kind).suggestions.extend(suggestion);
    }

    /// `g1_map` and `g2_map` hash a value onto a curve, with an optional domain separation tag.
    fn map_to_curve(
        &self,
        ctx: &mut Compiler,
        map: fn(HirId, Option<HirId>) -> Hir,
        ret: TypeId,
    ) -> Value {
        let bytes = ctx.builtins().types.bytes;

        self.expect_between(ctx, 1, 2);
        self.reject_spread(ctx);

        let data = self.arg_or_unresolved(ctx, 0, bytes);
        let dst = self.check_arg(ctx, 1, bytes);

        Value::new(ctx.alloc_hir(map(data, dst)), ret)
    }
}

fn value_or_unresolved(ctx: &mut Compiler, hir: Option<HirId>, ty: TypeId) -> Value {
    let hir = hir.unwrap_or_else(|| ctx.unresolved().hir);
    Value::new(hir, ty)
}

fn alternating_list_of(ctx: &mut Compiler, a: TypeId, b: TypeId) -> TypeId {
    let types = ctx.builtins().types;
    let mappings = HashMap::from([
        (types.alternating_list_generic_a, a),
        (types.alternating_list_generic_b, b),
    ]);
    substitute_with_mappings(ctx.types_mut(), types.alternating_list, &mappings)
}
