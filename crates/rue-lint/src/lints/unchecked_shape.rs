//! `unchecked_shape`: a solution value compared against nil where only the comparison's
//! truthiness is observed, without a shape guard.
//!
//! A parameter's declared type is an assumption about the value whoever provides the solution
//! passes, which nothing checks at run time unless the program guards it with `is`. Most
//! operations fail loudly on a malformed value, which fails the whole spend. Equality against
//! nil is different: the optimizer rewrites `(= x ())` to a plain truthiness test wherever only
//! the comparison's truthiness is observed (the condition of an `i`, an argument of `all` or
//! `any`, the operand of `not` — see `rue-lir/src/optimize/truthy.rs`), and a truthiness test
//! accepts a pair, which is truthy. So `if amount == 0 { .. }` takes the *else* branch when
//! `amount` is a pair instead of failing the spend with `= used on list`, and `assert amount !=
//! 0` *passes* for a pair. Comparisons against non-nil values still fail on pairs, and so does
//! equality evaluated as a value (a return value, a call argument, a binding that's read more
//! than once), which is why only truthiness-observed positions are reported.
//!
//! The lint reports a comparison with `==` or `!=` against nil (a nil literal or a constant
//! recognized as nil), and a nil check such as a `match` arm on a nil pattern (which the compiler
//! generates as a truthiness test too), where the other side derives from an unmarked
//! (`#[curried]`-less) parameter of an entrypoint whose declared type is an atom type. The
//! entrypoints are the functions the solution's arguments bind to: any file's `main` (each file
//! can be built on its own), and the main file's exports, with re-exports resolved to the
//! declaration they name, so a function re-exported from another file is checked whatever file
//! its body is in, and an exported constant that names a function is followed to it through
//! casts and constant aliases (a constant whose value is a block, an `if` or a field access
//! isn't). Tests are excluded. Positions where the comparison's truthiness is observed are
//! branch and `assert` conditions, the operands of `&&`, `||`, `&` and `|`, the operands of
//! `!` and of a nil comparison (the rewrite turns `(= x ())` into `not x`, so the other side's
//! truthiness is observed too), the branches of an `if` whose own value is observed, and
//! bindings that flow there (a binding read once is lowered where it's read, so
//! `let x = amount == 0; if x { .. }` flips too; an `inline let` always is).
//!
//! An `assert amount == 0` is *not* reported: a pair makes the rewritten condition falsy, so
//! the assert still raises — the spend still fails, just with a different error. `assert amount
//! != 0` is reported, since a pair makes it pass. `!=` lowers to `not (= ..)`, so it counts as
//! one `not` in the position model: `!(amount != 0)` in a value position is a double `not`,
//! which the optimizer collapses, dropping the comparison.
//!
//! What suppresses the warning is a guard that actually rejects pairs at run time *and* checks
//! exactly the parameter in question: a same-type `is` on an atom-typed value compiles to
//! nothing (the declaration is trusted), so the guard must be one whose check isn't implied,
//! such as `assert (amount as Any) is Int`. Only the airtight forms are accepted: an `assert`
//! of exactly such a guard earlier in the same block, an `if` whose condition is exactly such
//! a guard (narrowing its branches), a guard-and-return (`if !(x is T) { return .. }`), and
//! the left operand of `&&`. The guard's value must be the parameter itself, through
//! references, casts, single-value bindings and struct fields or tuple components resolved
//! through their constructor — a guard on a value that merely *may* derive from several
//! parameters (an `if` result, a list pattern) suppresses nothing. Marking the parameter `#[curried]`
//! also suppresses it, though the marker only documents the assumption — actually currying
//! the value is what fixes it when the coin is created.
//!
//! A field of a struct only passes its position to the field's value when the struct is
//! visible and substituted where it's read; a field of a bound struct was already evaluated as
//! a value. This is over-approximated in the safe direction: the field is extracted at compile
//! time only when its siblings can be dropped, so a sibling that can fail keeps the comparison
//! evaluated as a value, and a bound struct reached through a substituted one is checked at
//! the outermost binding only. Enum variants are recognized in `==`/`!=` too, through the
//! variant constant's discriminant.
//!
//! Known limits: values passed through function calls aren't followed (a helper function's own
//! comparisons aren't checked either — guard at the entrypoint; the same goes for a `for`
//! loop's item, a closure's result, and the atom fields of a struct or tuple parameter), a nil
//! produced by constant arithmetic or a call (`amount == 1 - 1`, `const Q: Int = 5 - 5`,
//! `a == Q`) isn't recognized, nor is a nil read from a struct field (`a == c.zero`), generic
//! type aliases aren't looked through, fields of an `if` result or a block aren't resolved, a
//! function reached only through an exported constant can't itself be marked `#[curried]` (it
//! isn't an export) — export the function directly to mark it — and an export of a non-main
//! file that no file re-exports isn't checked, even when built directly (`rue build v.rue
//! --export spend`), since the lint can't know which export will be built, a destructured
//! binding whose components can't be resolved through a visible constructor (a
//! list pattern, or a pattern over an `if` result or a call) names every parameter it may
//! derive from, and the right operand of `&&`/`||` is reported even when the lowering keeps it as a branch
//! value that still fails on a pair (whether it's evaluated either way is the lowering's
//! `is_eager_operand`, which a lint can't see) — over-approximations in the safe direction.
//! The lint reasons per comparison, so a pair that fails elsewhere on the same path (an
//! else-if chain, a sibling operation) still fails the spend, and those warnings are false
//! positives in the safe direction. A pathological chain of `inline let`s, each read under a
//! different guard set (a guard on every level), makes the memoized walk exponential — the
//! lowering itself is exponential on such programs too. A value used directly as a condition
//! (`if flag { .. }` on a `Bool` parameter) is a truthiness test by design, as in Chialisp —
//! no comparison is rewritten there, so it's out of scope. A parameter whose type includes nil
//! (`Bytes32 | nil`) is reported like any other atom type: its presence checks
//! (`if x is nil { .. }`) flip the same way, which is consistent but noisy — narrow the rule
//! here if that's unwanted.

use std::collections::{HashMap, HashSet};

use rue_diagnostic::{Lint, Note, SrcLoc};
use rue_hir::{
    BinaryOp, Block, DependencyGraph, FieldKind, FunctionKind, FunctionSymbol, Hir, HirId,
    Statement, Symbol, SymbolId, UnaryOp,
};
use rue_types::{AtomRestriction, Check, Type};

use crate::{LintContext, LintInput};

pub(crate) const LINTS: &[Lint] = &[Lint::UncheckedShape];

/// Where a comparison's truthiness is observed, and what it takes for the program to continue
/// past it: `Value` is a value position, where the comparison is evaluated as a value and still
/// fails on a pair; `Observed` is a position where only truthiness is observed, and the payload
/// is the truthiness the position requires for the program to continue (`None` if either outcome
/// continues, as in the condition of an `if`).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
enum Ctx {
    /// A value position. The payload is the number of `not`s around the position: a single `not`
    /// in a value position keeps the comparison as it is (it still fails on a pair), but a double
    /// one is collapsed by the optimizer, which drops the comparison.
    Value(u32),
    /// Only the truthiness is observed; the payload is what the position requires to continue.
    Observed(Option<bool>),
}

impl Ctx {
    /// The context of the operand of a `not` in this context.
    fn not_operand(self) -> Ctx {
        match self {
            // `not` observes its operand's truthiness, flipping what's required
            Ctx::Observed(required) => Ctx::Observed(required.map(|required| !required)),
            // A second `not` makes the optimizer collapse the pair, dropping the comparison
            Ctx::Value(depth) if depth >= 1 => Ctx::Observed(None),
            Ctx::Value(depth) => Ctx::Value(depth + 1),
        }
    }

    /// The context of an operand of `&&`, `||`, `&` or `|` in this context. The operands of
    /// `all` and `any` are always truthiness-observed, whatever the context of the whole; the
    /// right operand of `&&`/`||` is over-approximated as observed too (see the module docs).
    fn logic_operand(self, and: bool) -> Ctx {
        match self {
            // `all` continues only if every operand is truthy, `any` only if one is
            Ctx::Observed(Some(true)) => {
                if and {
                    Ctx::Observed(Some(true))
                } else {
                    Ctx::Observed(None)
                }
            }
            Ctx::Observed(Some(false)) => {
                if and {
                    Ctx::Observed(None)
                } else {
                    Ctx::Observed(Some(false))
                }
            }
            Ctx::Observed(None) => Ctx::Observed(None),
            Ctx::Value(_) => Ctx::Observed(None),
        }
    }
}

/// A site where a solution value is compared against nil in an observed position, and the
/// parameter it derives from. The srcloc is resolved when the site is found, since a node the
/// compiler generated (a `match` arm's check) may not have one of its own.
struct Site {
    parameter: SymbolId,
    srcloc: SrcLoc,
}

pub(crate) fn check(cx: &mut LintContext<'_>, input: &LintInput<'_>) {
    if !cx.is_enabled(Lint::UncheckedShape) {
        return;
    }

    let tests: HashSet<SymbolId> = cx.db().tests().map(|test| test.symbol).collect();

    // The functions the solution's arguments bind to: every file's `main` (each file can be
    // built on its own) and the main file's exports, with re-exports resolved to the declaration
    // they name, so a function re-exported from another file is checked whatever file its body
    // is in. Tests and external functions are excluded. An exported constant that names a
    // function is built as that function (see `entrypoint()`), so it's followed to the function,
    // through constant aliases.
    let mut functions = Vec::new();
    for &symbol in input.solution_entrypoints {
        if tests.contains(&symbol) {
            continue;
        }
        match cx.db().symbol(symbol) {
            Symbol::Function(function) => {
                if function.kind == FunctionKind::External {
                    continue;
                }
                functions.push((symbol, function.clone()));
            }
            Symbol::Constant(constant) => {
                let mut value = constant.value.hir;
                let mut seen = HashSet::from([symbol]);
                loop {
                    if let Hir::Cast(inner) = cx.db().hir(value) {
                        value = *inner;
                    } else if let Hir::Reference(next) = cx.db().hir(value)
                        && let Symbol::Constant(c) = cx.db().symbol(*next)
                        && seen.insert(*next)
                    {
                        value = c.value.hir;
                    } else {
                        break;
                    }
                }
                if let Hir::Reference(function) | Hir::Lambda(function) = cx.db().hir(value)
                    && let Symbol::Function(f) = cx.db().symbol(*function)
                    && f.kind != FunctionKind::External
                    && !tests.contains(function)
                {
                    functions.push((*function, f.clone()));
                }
            }
            _ => {}
        }
    }

    let mut seen = HashSet::new();
    functions.retain(|(symbol, _)| seen.insert(*symbol));

    // Report in source order, so the diagnostics don't depend on hash iteration order
    functions.sort_by_key(|(_, function)| {
        cx.db()
            .hir_srcloc(function.body)
            .map(|srcloc| (format!("{:?}", srcloc.source.kind), srcloc.span.start))
            .unwrap_or_default()
    });

    for (symbol, function) in functions {
        check_function(cx, input, symbol, &function);
    }
}

fn check_function(
    cx: &mut LintContext<'_>,
    input: &LintInput<'_>,
    symbol: SymbolId,
    function: &FunctionSymbol,
) {
    // The parameters that come from the solution: not marked `#[curried]`, with a declared type
    // that is an atom type (unions count when every member is one, such as `Bool`,
    // `Bytes32 | nil` or an enum, whose variants encode as their discriminant atom). `Any`
    // makes no assumption, and structs, lists and mixed unions can hold a pair, so a pair in
    // them is valid input rather than a malformed one.
    let mut solution = HashMap::new();
    for &parameter in &function.parameters {
        let Symbol::Parameter(parameter_symbol) = cx.db().symbol(parameter) else {
            continue;
        };
        if parameter_symbol.curried || cx.contains_unresolved(parameter_symbol.ty) {
            continue;
        }
        if is_atom_type(cx.db(), parameter_symbol.ty) {
            solution.insert(parameter, parameter_symbol.name.clone());
        }
    }
    if solution.is_empty() {
        return;
    }

    // The same reference counts the lowering uses to decide that a binding read once is lowered
    // where it's read, which is what makes `let x = amount == 0; if x { .. }` flip
    let graph = DependencyGraph::build(cx.db(), symbol, input.options);

    let mut analysis = Analysis {
        db: cx.db(),
        solution: &solution,
        graph: &graph,
        taint: HashMap::new(),
        visiting: HashSet::new(),
        demanded: HashSet::new(),
        walked_fields: HashSet::new(),
        walked_functions: HashSet::new(),
        statement_srcloc: None,
        sites: Vec::new(),
        reported: HashSet::new(),
    };

    analysis.walk(function.body, Ctx::Value(0), &HashSet::new());

    // Report in source order, so the diagnostics don't depend on hash iteration order
    analysis.sites.sort_by_key(|site| {
        (
            site.srcloc.span.start,
            solution[&site.parameter]
                .as_ref()
                .map(|name| name.text().to_string())
                .unwrap_or_default(),
        )
    });

    // Report at each site, naming the parameter and its declared type
    for site in analysis.sites {
        let Some(name) = solution[&site.parameter].as_ref() else {
            continue;
        };
        let Symbol::Parameter(parameter) = cx.db().symbol(site.parameter) else {
            continue;
        };
        let ty = cx.type_name(function.scope, parameter.ty);
        let name = name.text().to_string();
        if let Some(diagnostic) = cx.report(
            Lint::UncheckedShape,
            site.srcloc,
            format!(
                "`{name}` comes from the solution and is declared `{ty}`, which nothing checks at run time; compared against nil where only the comparison's truthiness is observed, it's compiled to a truthiness test that a pair passes, so a malformed value is silently treated as non-nil instead of failing the spend"
            ),
        ) {
            diagnostic.notes.push(Note::new(format!(
                "Mark the parameter `#[curried]` if the value is fixed when the coin is created (the marker only documents this; actually currying the value is what fixes it), guard its shape first with a check that fails on pairs, such as `assert ({name} as Any) is {ty}`, or allow `unchecked_shape` if the declared type is an accepted assumption"
            )));
        }
    }
}

/// Whether the type is an atom type (`Int`, `Bytes`, `Bytes32`, `Bool`, an enum, …), looking
/// through references, aliases and unions whose members are all atom types. An enum variant is
/// a struct with only a `{discriminant}` field, which encodes as that discriminant atom.
/// Anything else can hold a pair, so a pair in it is valid input rather than a malformed one.
fn is_atom_type(db: &rue_hir::Database, mut ty: rue_types::TypeId) -> bool {
    loop {
        match db.ty(ty) {
            Type::Ref(inner) => ty = *inner,
            Type::Alias(alias) => ty = alias.inner,
            Type::Atom(_) => return true,
            Type::Struct(struct_) => {
                return struct_.fields.len() == 1 && struct_.fields.contains("{discriminant}");
            }
            Type::Union(union) => {
                return union.types.iter().all(|&member| is_atom_type(db, member));
            }
            _ => return false,
        }
    }
}

/// Whether the check is a nil check: whether the value is nil, which the compiler generates as a
/// truthiness test that a pair passes (see `generate_check_hir` and `opt_truthy`).
fn is_nil_check(check: &Check) -> bool {
    match check {
        Check::IsAtom {
            can_be_truthy: false,
        } => true,
        Check::Atom(AtomRestriction::Value(bytes)) => bytes.is_empty(),
        _ => false,
    }
}

/// Whether the check rejects a pair, so a value that passes it is an atom. `Check::None` isn't:
/// a same-type `is` on an atom-typed value compiles to nothing, since the declaration is trusted.
fn rejects_pairs(check: &Check) -> bool {
    match check {
        Check::IsAtom { .. } | Check::Atom(_) | Check::Impossible => true,
        Check::And(checks) => checks.iter().any(rejects_pairs),
        Check::Or(checks) => checks.iter().all(rejects_pairs),
        _ => false,
    }
}

/// The guards as a sorted vector, for use in a memo key.
fn guards_key(guarded: &HashSet<SymbolId>) -> Vec<SymbolId> {
    let mut guards: Vec<SymbolId> = guarded.iter().copied().collect();
    guards.sort_by_key(SymbolId::index);
    guards
}

struct Analysis<'a> {
    db: &'a rue_hir::Database,
    solution: &'a HashMap<SymbolId, Option<rue_diagnostic::Name>>,
    graph: &'a DependencyGraph,
    taint: HashMap<HirId, HashSet<SymbolId>>,
    visiting: HashSet<HirId>,
    /// Bindings whose value has been walked at a position under a set of guards, to not walk
    /// them twice. The guards are part of the key: a read inside a guarded region must not mark
    /// the binding as walked for a later unguarded read.
    demanded: HashSet<(SymbolId, Ctx, Vec<SymbolId>)>,
    /// Resolved struct fields walked at a position under a set of guards, for the same reason
    walked_fields: HashSet<(HirId, Ctx, Vec<SymbolId>)>,
    walked_functions: HashSet<SymbolId>,
    /// The srcloc of the statement being walked, which a generated node falls back to
    statement_srcloc: Option<SrcLoc>,
    sites: Vec<Site>,
    reported: HashSet<(HirId, SymbolId)>,
}

impl Analysis<'_> {
    /// Whether a binding or constant is substituted where it's read, by the same rules the
    /// lowering uses: `inline`, or read exactly once, not repeated, and — when a loop refers to
    /// it from outside — a literal (anything else would be evaluated again for each item).
    fn substituted(&self, symbol: SymbolId, inline: bool, value: HirId) -> bool {
        if inline {
            return true;
        }
        if self.graph.references(symbol) != 1 || self.graph.is_repeated(symbol) {
            return false;
        }
        !self.graph.is_loop_capture(symbol) || self.db.is_literal_hir(value)
    }

    /// Whether a field access passes its position through to the field's value: only when the
    /// base is a visible constructor or a binding that's substituted where it's read. A field of
    /// a bound struct was already evaluated as a value when the struct was constructed.
    fn field_position_passes(&self, base: HirId) -> bool {
        rue_types::grow_stack(|| self.field_position_passes_inner(base))
    }

    fn field_position_passes_inner(&self, base: HirId) -> bool {
        match self.db.hir(base) {
            Hir::Struct(_) | Hir::Pair(..) => true,
            Hir::Reference(symbol) => match self.db.symbol(*symbol) {
                Symbol::Binding(binding) => {
                    self.substituted(*symbol, binding.inline, binding.value.hir)
                }
                _ => false,
            },
            Hir::FieldAccess(access) => self.field_position_passes_inner(access.value),
            _ => false,
        }
    }

    /// The solution parameters a value derives from: the parameters themselves, and values built
    /// from them by bindings, casts, branches and constructors — the constructs that preserve the
    /// value's shape. Operations aren't followed: they fail on a malformed value or normalize it
    /// to an atom, so their result is only reached with a well-shaped one. Function calls aren't
    /// followed either, since the callee may check or transform the value. A struct field is
    /// resolved through its constructor when it can be, so a field comparison blames the
    /// parameter the field actually holds; `.length` stops the taint, since `strlen` fails on a
    /// pair.
    fn taint(&mut self, hir: HirId) -> HashSet<SymbolId> {
        rue_types::grow_stack(|| self.taint_inner(hir))
    }

    fn taint_inner(&mut self, hir: HirId) -> HashSet<SymbolId> {
        if let Some(taint) = self.taint.get(&hir) {
            return taint.clone();
        }
        if !self.visiting.insert(hir) {
            return HashSet::new();
        }
        let mut result = HashSet::new();
        match self.db.hir(hir) {
            Hir::Reference(symbol) => match self.db.symbol(*symbol) {
                Symbol::Parameter(_) if self.solution.contains_key(symbol) => {
                    result.insert(*symbol);
                }
                Symbol::Binding(binding) => result = self.taint(binding.value.hir),
                _ => {}
            },
            Hir::Cast(inner) => result = self.taint(*inner),
            Hir::If(_, then, else_, _) => {
                result = self.taint(*then);
                result.extend(self.taint(*else_));
            }
            Hir::Block(block) => {
                if let Some(body) = block.reachable_body() {
                    result = self.taint(body);
                }
            }
            Hir::FieldAccess(access) => match &access.kind {
                // `strlen` fails on a pair, so the length is only reached with an atom
                FieldKind::Length => {}
                FieldKind::Path(_) => {
                    if let Some(field) = self.resolve_field(access.value, &access.name) {
                        result = self.taint(field);
                    } else {
                        // Can't tell which field this is: over-approximate with the whole value
                        result = self.taint(access.value);
                    }
                }
            },
            // `&&` and `||` lower to an `if` whose value is the raw right operand — the
            // left operand decides the branch and comes out as a constant atom — so a pair
            // in the right operand passes through. `&` and `|` normalize to an atom.
            Hir::Binary(BinaryOp::And | BinaryOp::Or, _, right) => result = self.taint(*right),
            // Constructors keep their components' shapes
            Hir::Pair(..) | Hir::List(_) | Hir::Struct(_) => {
                for child in self.db.hir(hir).children() {
                    result.extend(self.taint(child));
                }
            }
            _ => {}
        }
        self.visiting.remove(&hir);
        self.taint.insert(hir, result.clone());
        result
    }

    /// The value of a named field of a struct constructor the base resolves to, looking through
    /// bindings and `if` results. `None` when the base isn't a constructor that's visible here
    /// (a struct parameter, a call result, …).
    fn resolve_field(&self, base: HirId, name: &str) -> Option<HirId> {
        rue_types::grow_stack(|| self.resolve_field_inner(base, name))
    }

    fn resolve_field_inner(&self, base: HirId, name: &str) -> Option<HirId> {
        match self.db.hir(base) {
            Hir::Struct(initializer) => initializer
                .fields
                .iter()
                .find(|field| field.name == name)
                .map(|field| field.value),
            Hir::Reference(symbol) => match self.db.symbol(*symbol) {
                Symbol::Binding(binding) => self.resolve_field(binding.value.hir, name),
                _ => None,
            },
            // A nested access resolves through the inner one first
            Hir::FieldAccess(access) => {
                let inner = self.resolve_field(access.value, &access.name)?;
                self.resolve_field(inner, name)
            }
            // A tuple's fields are positional
            Hir::Pair(first, rest) => match name {
                "first" => Some(*first),
                "rest" => Some(*rest),
                _ => None,
            },
            // An `if` result isn't resolved: the branches may hold different parameters, and
            // guessing one would blame the wrong one
            _ => None,
        }
    }

    /// The one solution parameter a value *is*, through references, casts, single-value bindings
    /// and struct fields or tuple components resolved through their constructor — the value a
    /// guard actually checks. Unlike the taint, this doesn't go through `if` results or list
    /// patterns: a guard on a value that may derive from several parameters checks none of them
    /// exactly.
    fn exact_param(&mut self, hir: HirId) -> Option<SymbolId> {
        rue_types::grow_stack(|| self.exact_param_inner(hir))
    }

    fn exact_param_inner(&mut self, hir: HirId) -> Option<SymbolId> {
        match self.db.hir(hir) {
            Hir::Reference(symbol) => match self.db.symbol(*symbol) {
                Symbol::Parameter(_) if self.solution.contains_key(symbol) => Some(*symbol),
                Symbol::Binding(binding) => {
                    let value = binding.value.hir;
                    self.exact_param(value)
                }
                _ => None,
            },
            Hir::Cast(inner) => self.exact_param(*inner),
            Hir::FieldAccess(access) => match &access.kind {
                FieldKind::Path(_) => {
                    let field = self.resolve_field(access.value, &access.name)?;
                    self.exact_param(field)
                }
                FieldKind::Length => None,
            },
            _ => None,
        }
    }

    /// Whether the node is nil: a nil literal, or a constant or binding whose value is nil and
    /// that's substituted where it's read (`inline`, or read exactly once outside a loop) — a
    /// nil that's bound is a path to the optimizer, not a nil, so the comparison still fails on
    /// a pair.
    fn is_nil(&mut self, hir: HirId) -> bool {
        rue_types::grow_stack(|| self.is_nil_inner(hir))
    }

    fn is_nil_inner(&mut self, hir: HirId) -> bool {
        match self.db.hir(hir) {
            Hir::Nil => true,
            Hir::Int(value) => value.to_string() == "0",
            Hir::Bytes(bytes) => bytes.is_empty(),
            Hir::String(string) => string.is_empty(),
            Hir::Bool(value) => !value,
            Hir::Cast(inner) => self.is_nil(*inner),
            Hir::Const(expression) => {
                let value = expression.result.unwrap_or(expression.value);
                self.is_nil(value)
            }
            Hir::Reference(symbol) => {
                let (inline, value) = match self.db.symbol(*symbol) {
                    Symbol::Constant(constant) => (constant.inline, Some(constant.value.hir)),
                    Symbol::Binding(binding) => (binding.inline, Some(binding.value.hir)),
                    _ => (false, None),
                };
                match value {
                    Some(value) => self.substituted(*symbol, inline, value) && self.is_nil(value),
                    None => false,
                }
            }
            // An enum variant encodes as its discriminant atom, so a variant constant whose
            // discriminant is nil is nil
            Hir::Struct(initializer)
                if initializer.tail.is_none()
                    && initializer.fields.len() == 1
                    && initializer.fields[0].name == "{discriminant}" =>
            {
                self.is_nil(initializer.fields[0].value)
            }
            _ => false,
        }
    }

    /// The node stripped of casts and `not`s, if it's exactly a type guard, along with whether
    /// it's negated. Only an exact guard narrows anything: a compound condition (`&&`, `||`, …)
    /// doesn't, since which part runs depends on the values.
    fn exact_guard(&self, hir: HirId) -> Option<(rue_hir::Guard, bool)> {
        let mut node = hir;
        let mut negated = false;
        loop {
            match self.db.hir(node) {
                Hir::Cast(inner) => node = *inner,
                Hir::Unary(UnaryOp::Not, inner) => {
                    negated = !negated;
                    node = *inner;
                }
                Hir::Guard(guard) => return Some((guard.clone(), negated)),
                _ => return None,
            }
        }
    }

    /// The parameter an exact guard checks, if its check rejects pairs at run time and the
    /// guard's value is exactly that parameter.
    fn guard_parameter(&mut self, hir: HirId) -> Option<(bool, SymbolId)> {
        let (guard, negated) = self.exact_guard(hir)?;
        if !rejects_pairs(&guard.runtime_check()) {
            return None;
        }
        let parameter = self.exact_param(guard.value)?;
        Some((negated, parameter))
    }

    /// Reports a site unless the position requires truthiness for the program to continue: a
    /// pair is truthy, so every reported comparison comes out *falsy* for it (`== nil`, and a
    /// nil check; `!=` is handled as a `not`), so only a position that requires falsy — or
    /// either outcome — lets the pair continue where the spend would have failed. The srcloc
    /// falls back to the given nodes, then the enclosing statement, then the parameter's name,
    /// since a generated node may have none of its own.
    fn report_site(
        &mut self,
        hir: HirId,
        parameter: SymbolId,
        required: Option<bool>,
        fallbacks: &[HirId],
    ) {
        if required == Some(true) {
            return;
        }
        let Some(srcloc) = self
            .db
            .hir_srcloc(hir)
            .cloned()
            .or_else(|| {
                fallbacks
                    .iter()
                    .find_map(|&fallback| self.db.hir_srcloc(fallback).cloned())
            })
            .or_else(|| self.statement_srcloc.clone())
            .or_else(|| {
                self.solution
                    .get(&parameter)
                    .and_then(|name| name.as_ref())
                    .and_then(|name| name.srcloc().cloned())
            })
        else {
            return;
        };
        if self.reported.insert((hir, parameter)) {
            self.sites.push(Site { parameter, srcloc });
        }
    }

    /// Walks the node at the given position. `guarded` holds the parameters narrowed by the
    /// guards around the current position. The walk recurses through binding chains, which can
    /// be as deep as a chain of `let`s is long, so every cycle grows the stack.
    fn walk(&mut self, hir: HirId, ctx: Ctx, guarded: &HashSet<SymbolId>) {
        rue_types::grow_stack(|| self.walk_inner(hir, ctx, guarded));
    }

    fn walk_inner(&mut self, hir: HirId, ctx: Ctx, guarded: &HashSet<SymbolId>) {
        match self.db.hir(hir) {
            Hir::Binary(op @ (BinaryOp::Eq | BinaryOp::Ne), left, right) => {
                // `!=` lowers to `not (= ..)`, so it counts as one `not` in the position model
                let site_ctx = if matches!(op, BinaryOp::Ne) {
                    ctx.not_operand()
                } else {
                    ctx
                };
                let left_nil = self.is_nil(*left);
                let right_nil = self.is_nil(*right);
                let nil_side = left_nil || right_nil;
                if let Ctx::Observed(required) = site_ctx
                    && nil_side
                {
                    let other = if left_nil { *right } else { *left };
                    // A pair is truthy, so against nil the comparison comes out falsy
                    for parameter in self.taint(other) {
                        if self.solution.contains_key(&parameter) && !guarded.contains(&parameter) {
                            self.report_site(hir, parameter, required, &[*left, *right]);
                        }
                    }
                }
                // The rewrite turns `(= x ())` into `not x`, so the other side's truthiness is
                // observed too — a comparison of comparisons flips as well. A single `not`
                // around a nil comparison observes the operands too, but not the comparison
                // itself (`!(a == 0)` in a value position still fails on a pair).
                let operand_ctx = match site_ctx {
                    Ctx::Observed(_) if nil_side => site_ctx.not_operand(),
                    Ctx::Value(1) if nil_side => Ctx::Observed(None),
                    _ => Ctx::Value(0),
                };
                self.walk(*left, operand_ctx, guarded);
                self.walk(*right, operand_ctx, guarded);
            }
            Hir::Binary(BinaryOp::And, left, right) => {
                self.walk_logic(*left, *right, true, true, ctx, guarded);
            }
            Hir::Binary(BinaryOp::Or, left, right) => {
                self.walk_logic(*left, *right, false, false, ctx, guarded);
            }
            // `&` and `|` lower to `all` and `any`, whose arguments are always
            // truthiness-observed and all evaluated, so no guard propagates across them
            Hir::Binary(BinaryOp::All, left, right) => {
                self.walk_logic(*left, *right, true, false, ctx, guarded);
            }
            Hir::Binary(BinaryOp::Any, left, right) => {
                self.walk_logic(*left, *right, false, false, ctx, guarded);
            }
            Hir::Unary(UnaryOp::Not, inner) => {
                self.walk(*inner, ctx.not_operand(), guarded);
            }
            Hir::If(condition, then, else_, _) => {
                let (then_guarded, else_guarded) = self.narrowing(*condition, guarded);
                self.walk(*condition, Ctx::Observed(None), guarded);
                // The branches are observed only if the `if`'s own value is. A single `not`
                // around an `if` observes the taken branch's truthiness (unlike a plain
                // comparison, whose replacement is a `not` the optimizer keeps), so `Value(1)`
                // is observed here.
                let branch_ctx = match ctx {
                    Ctx::Value(1) => Ctx::Observed(None),
                    other => other,
                };
                self.walk(*then, branch_ctx, &then_guarded);
                self.walk(*else_, branch_ctx, &else_guarded);
            }
            Hir::Block(block) => self.walk_block(block, ctx, guarded),
            Hir::Guard(guard) => {
                let nil_check = is_nil_check(&guard.runtime_check());
                if let Ctx::Observed(required) = ctx
                    && nil_check
                {
                    // A nil check generated as a truthiness test comes out falsy for a pair
                    for parameter in self.taint(guard.value) {
                        if self.solution.contains_key(&parameter) && !guarded.contains(&parameter) {
                            self.report_site(hir, parameter, required, &[guard.value]);
                        }
                    }
                }
                // A nil check observes whether its value is nil, so the value's own truthiness
                // is observed too (a `match` on a comparison flips)
                let value_ctx = if nil_check && matches!(ctx, Ctx::Observed(_)) {
                    ctx.not_operand()
                } else {
                    Ctx::Value(0)
                };
                self.walk(guard.value, value_ctx, guarded);
            }
            Hir::Cast(inner) => self.walk(*inner, ctx, guarded),
            Hir::FieldAccess(access) => {
                // The base is always walked at a value position: a constructor's fields are
                // evaluated there, and their own conditions are still observed
                self.walk(access.value, Ctx::Value(0), guarded);
                // A field of a visible, substituted constructor is extracted at compile time,
                // so the field's value takes the access's position. A field of a bound struct
                // was already evaluated as a value, and anything unresolvable is a value
                // position.
                let field = match &access.kind {
                    FieldKind::Path(_) => self.resolve_field(access.value, &access.name),
                    FieldKind::Length => None,
                };
                if let Some(field) = field
                    && self.field_position_passes(access.value)
                    && self.walked_fields.insert((field, ctx, guards_key(guarded)))
                {
                    self.walk(field, ctx, guarded);
                }
            }
            Hir::Reference(symbol) => {
                let (binding_value, inline, function) = match self.db.symbol(*symbol) {
                    Symbol::Binding(binding) => (Some(binding.value.hir), binding.inline, None),
                    Symbol::Function(function) => (None, false, Some(function.clone())),
                    _ => (None, false, None),
                };
                if let Some(value) = binding_value {
                    // A binding that's substituted where it's read carries the position of the
                    // read into its value
                    if self.substituted(*symbol, inline, value)
                        && self.demanded.insert((*symbol, ctx, guards_key(guarded)))
                    {
                        self.walk(value, ctx, guarded);
                    }
                } else if let Some(function) = function
                    && matches!(
                        function.kind,
                        FunctionKind::Loop
                            | FunctionKind::BinaryTree
                            | FunctionKind::Sequential
                            | FunctionKind::Inline
                    )
                    && self.walked_functions.insert(*symbol)
                {
                    // A `for` loop (or an inline function) runs its body with the enclosing
                    // environment, so its comparisons are checked too
                    self.walk(function.body, Ctx::Value(0), guarded);
                }
            }
            Hir::Lambda(symbol) => {
                if self.walked_functions.insert(*symbol)
                    && let Symbol::Function(function) = self.db.symbol(*symbol)
                {
                    let body = function.body;
                    self.walk(body, Ctx::Value(0), guarded);
                }
            }
            node => {
                for child in node.children() {
                    self.walk(child, Ctx::Value(0), guarded);
                }
            }
        }
    }

    /// Walks the operands of `&&`, `||`, `&` or `|`. The left operand of `&&` guards the right
    /// one when it's exactly a guard that rejects pairs, since `&&` short-circuits; `&` and `|`
    /// evaluate both operands, so nothing propagates across them.
    fn walk_logic(
        &mut self,
        left: HirId,
        right: HirId,
        and: bool,
        propagate: bool,
        ctx: Ctx,
        guarded: &HashSet<SymbolId>,
    ) {
        let operand = ctx.logic_operand(and);
        self.walk(left, operand, guarded);
        let mut right_guarded = guarded.clone();
        if and
            && propagate
            && let Some((false, parameter)) = self.guard_parameter(left)
        {
            right_guarded.insert(parameter);
        }
        self.walk(right, operand, &right_guarded);
    }

    /// The guarded sets of an `if`'s branches: an exact guard that rejects pairs narrows the
    /// branch that runs when it passes.
    fn narrowing(
        &mut self,
        condition: HirId,
        guarded: &HashSet<SymbolId>,
    ) -> (HashSet<SymbolId>, HashSet<SymbolId>) {
        let mut then_guarded = guarded.clone();
        let mut else_guarded = guarded.clone();
        if let Some((negated, parameter)) = self.guard_parameter(condition) {
            if negated {
                else_guarded.insert(parameter);
            } else {
                then_guarded.insert(parameter);
            }
        }
        (then_guarded, else_guarded)
    }

    fn walk_block(&mut self, block: &Block, body_ctx: Ctx, guarded: &HashSet<SymbolId>) {
        let mut guarded = guarded.clone();
        for statement in block.reachable_statements() {
            self.statement_srcloc = match statement {
                Statement::Let(_, srcloc)
                | Statement::Return(_, srcloc)
                | Statement::Assert(_, _, srcloc)
                | Statement::Raise(_, srcloc)
                | Statement::Debug(_, srcloc) => Some(srcloc.clone()),
                Statement::If(statement) => Some(statement.srcloc.clone()),
                Statement::Control(statement) => Some(statement.srcloc.clone()),
                Statement::Expr(statement) => Some(statement.srcloc.clone()),
            };
            match statement {
                Statement::Let(symbol, _) => {
                    // The value of a binding is stored in its symbol, not in the block
                    if let Symbol::Binding(binding) = self.db.symbol(*symbol) {
                        let value = binding.value.hir;
                        // Walked here at a value position; a read elsewhere may still carry its
                        // own position into the value
                        self.demanded
                            .insert((*symbol, Ctx::Value(0), guards_key(&guarded)));
                        self.walk(value, Ctx::Value(0), &guarded);
                    }
                }
                Statement::If(statement) => {
                    let (then_guarded, _) = self.narrowing(statement.condition, &guarded);
                    self.walk(statement.condition, Ctx::Observed(None), &guarded);
                    self.walk(statement.then, Ctx::Value(0), &then_guarded);
                    // A guard-and-return (`if !(x is T) { return .. }`) guards the rest of the
                    // block, since the branch that fails the check leaves
                    if let Some((true, parameter)) = self.guard_parameter(statement.condition)
                        && block_diverges(self.db, statement.then)
                    {
                        guarded.insert(parameter);
                    }
                }
                Statement::Assert(condition, _, _) => {
                    self.walk(*condition, Ctx::Observed(Some(true)), &guarded);
                    // An assert of exactly a guard that rejects pairs guards the rest of the
                    // block: a pair fails the assert, which fails the spend
                    if let Some((false, parameter)) = self.guard_parameter(*condition) {
                        guarded.insert(parameter);
                    }
                }
                _ => {
                    for hir in statement.lowered_hirs(true) {
                        self.walk(hir, Ctx::Value(0), &guarded);
                    }
                }
            }
        }
        if let Some(body) = block.reachable_body() {
            self.walk(body, body_ctx, &guarded);
        }
    }
}

/// Whether a block always leaves (returns or raises), so nothing after it is reached: every
/// statement before the last only binds or evaluates, and the last returns or raises.
fn block_diverges(db: &rue_hir::Database, hir: HirId) -> bool {
    let Hir::Block(block) = db.hir(hir) else {
        return false;
    };
    if block.reachable_body().is_some() {
        return false;
    }
    let statements = block.reachable_statements();
    let Some((last, rest)) = statements.split_last() else {
        return false;
    };
    if !matches!(last, Statement::Return(..) | Statement::Raise(..)) {
        return false;
    }
    rest.iter().all(|statement| {
        matches!(
            statement,
            Statement::Let(..) | Statement::Expr(_) | Statement::Debug(..)
        )
    })
}
