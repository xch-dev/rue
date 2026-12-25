use std::collections::HashSet;

use rue_diagnostic::{Applicability, Lint, SourceKind, Suggestion};
use rue_hir::{Builtin, Database, FunctionSymbol, Hir, HirId, Statement, Symbol, UnaryOp};

use crate::{
    HirLintPass, LintContext, LintInput,
    text::{Position, comment_count, text_at},
};

/// A `keccak256_verify` call checks a hash inside of the softfork guard before hard fork 2, where
/// `keccak256` isn't available. After it, the same check can be written as an `assert`. The lint is
/// only reported by default with `hard_fork_2` (see `Lint::default_level_for`), and the `assert` is
/// only suggested then, since `keccak256` is an error without it.
#[derive(Debug)]
pub(crate) struct NeedlessKeccak256Verify {
    hard_fork_2: bool,
}

impl NeedlessKeccak256Verify {
    pub(crate) fn new(input: &LintInput<'_>) -> Self {
        Self {
            hard_fork_2: input.hard_fork_2,
        }
    }
}

impl HirLintPass for NeedlessKeccak256Verify {
    fn lints(&self) -> &'static [Lint] {
        &[Lint::NeedlessKeccak256Verify]
    }

    fn check_hir(&mut self, cx: &mut LintContext<'_>, hir: HirId, node: &Hir) {
        let Hir::Keccak256Verify(value, hash) = *node else {
            return;
        };

        let db = cx.db();

        let Some(srcloc) = db.hir_srcloc(hir).cloned() else {
            return;
        };

        // The call can only be replaced with an `assert` statement where it's a statement. As the
        // final expression of a block, removing it would leave the block without a value, which
        // most blocks must have
        // `keccak256` must also name the builtin where the call is, rather than an item that shadows
        // it, which the `assert` would call instead
        let replaced = (self.hard_fork_2
            && names_builtin(db, hir, Builtin::Keccak256 { inline: false }))
        .then(|| cx.parent())
        .flatten()
        .and_then(|parent| match db.hir(parent) {
            Hir::Block(block) => block
                .statements
                .iter()
                .find_map(|statement| match statement {
                    Statement::Expr(statement) if statement.hir == hir => {
                        Some(statement.srcloc.clone())
                    }
                    _ => None,
                }),
            _ => None,
        });

        let replacement = replaced.and_then(|replaced| {
            let value = text_at(db, value, Position::Whole)?;
            let hash = text_at(db, hash, Position::Operand)?;
            let text = replaced.text();

            // A statement's location starts at its attributes, which the suggestion would have to
            // move, and comments outside of the arguments would be dropped
            if text.starts_with('#')
                || comment_count(text) != comment_count(&value) + comment_count(&hash)
            {
                return None;
            }

            Some((replaced, format!("assert keccak256({value}) == {hash};")))
        });

        let Some(diagnostic) = cx.report(
            Lint::NeedlessKeccak256Verify,
            srcloc,
            "This `keccak256_verify` can be written as an `assert` of `keccak256` after hard fork 2",
        ) else {
            return;
        };

        if let Some((replaced, replacement)) = replacement {
            diagnostic.suggestions.push(Suggestion::replace(
                "Replace it with an `assert`",
                replaced,
                replacement,
                Applicability::MachineApplicable,
            ));
        }
    }
}

/// Tree hashes computed with `tree_hash`, `tree_hash_atom` or `tree_hash_pair` from the standard
/// library, which `sha256tree` computes for less cost. The operator is only available after hard
/// fork 2, so the lint is only reported with `hard_fork_2`, where it warns by default (see
/// `Lint::default_level_for`).
///
/// A `tree_hash_pair` call is only reported when both of its arguments are tree hashes of values
/// in the same way (or `sha256tree` calls), since it can only be replaced with the hash of the
/// pair of those values. Such a call covers the calls in its arguments, which aren't reported by
/// themselves. A `tree_hash_pair` of other hashes, as in `curry_tree_hash`, can't be replaced.
/// Calls in a `const` expression aren't reported, since it's evaluated at compile time.
#[derive(Debug)]
pub(crate) struct ManualSha256tree {
    hard_fork_2: bool,
    /// The calls in the arguments of a `tree_hash_pair` that's reported, which are replaced along
    /// with it. The walk visits the pair before its arguments.
    covered: HashSet<HirId>,
}

impl ManualSha256tree {
    pub(crate) fn new(input: &LintInput<'_>) -> Self {
        Self {
            hard_fork_2: input.hard_fork_2,
            covered: HashSet::new(),
        }
    }
}

impl HirLintPass for ManualSha256tree {
    fn lints(&self) -> &'static [Lint] {
        &[Lint::ManualSha256tree]
    }

    fn check_hir(&mut self, cx: &mut LintContext<'_>, hir: HirId, node: &Hir) {
        if !self.hard_fork_2 || !matches!(node, Hir::FunctionCall(_)) || self.covered.remove(&hir) {
            return;
        }

        let db = cx.db();

        // A `const` expression is evaluated at compile time, so what it costs doesn't matter
        if cx
            .parents()
            .iter()
            .any(|&parent| matches!(db.hir(parent), Hir::Const(_)))
        {
            return;
        }

        let mut inner = Vec::new();

        let Some(tree) = hashed_tree(db, hir, &mut inner) else {
            return;
        };

        self.covered.extend(inner);

        let Some(srcloc) = db.hir_srcloc(hir).cloned() else {
            return;
        };

        // `sha256tree` must name the builtin where the call is, rather than an item that shadows it,
        // and comments outside of the hashed values would be dropped
        let replacement = names_builtin(db, hir, Builtin::Sha256Tree)
            .then(|| tree_text(db, &tree))
            .flatten()
            .filter(|value| comment_count(srcloc.text()) == comment_count(value))
            .map(|value| format!("sha256tree({value})"));

        let Some(diagnostic) = cx.report(
            Lint::ManualSha256tree,
            srcloc.clone(),
            "This tree hash can be computed with the `sha256tree` operator after hard fork 2, which costs less",
        ) else {
            return;
        };

        if let Some(replacement) = replacement {
            diagnostic.suggestions.push(Suggestion::replace(
                "Replace it with `sha256tree`",
                srcloc,
                replacement,
                Applicability::MachineApplicable,
            ));
        }
    }
}

/// The value whose tree hash a node computes, as a tree of the values that are hashed.
#[derive(Debug)]
enum Tree {
    Value(HirId),
    Pair(Box<Tree>, Box<Tree>),
}

/// The functions of the standard library's `tree_hash` module.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum TreeHashFunction {
    TreeHash,
    Atom,
    Pair,
}

/// The value whose tree hash the node computes, if it's a call to `tree_hash` or `tree_hash_atom`,
/// a `tree_hash_pair` of two such hashes, or `sha256tree` itself. The calls in the arguments of a
/// `tree_hash_pair` are added to `inner`.
fn hashed_tree(db: &Database, hir: HirId, inner: &mut Vec<HirId>) -> Option<Tree> {
    match db.hir(db.without_casts(hir)) {
        Hir::Unary(UnaryOp::Sha256Tree, value) => Some(Tree::Value(*value)),
        Hir::FunctionCall(call) if call.nil_terminated => {
            match (
                std_tree_hash_function(db, call.function)?,
                call.args.as_slice(),
            ) {
                (TreeHashFunction::TreeHash | TreeHashFunction::Atom, &[value]) => {
                    Some(Tree::Value(value))
                }
                (TreeHashFunction::Pair, &[first, rest]) => {
                    inner.extend([db.without_casts(first), db.without_casts(rest)]);

                    Some(Tree::Pair(
                        Box::new(hashed_tree(db, first, inner)?),
                        Box::new(hashed_tree(db, rest, inner)?),
                    ))
                }
                (
                    TreeHashFunction::TreeHash | TreeHashFunction::Atom | TreeHashFunction::Pair,
                    _,
                ) => None,
            }
        }
        _ => None,
    }
}

/// The function in the standard library's `tree_hash` module that's called, if it is one.
fn std_tree_hash_function(db: &Database, function: HirId) -> Option<TreeHashFunction> {
    let Hir::Reference(symbol) = db.hir(db.without_casts(function)) else {
        return None;
    };

    let Symbol::Function(function) = db.symbol(*symbol) else {
        return None;
    };

    tree_hash_function(function)
}

/// Which function of the standard library's `tree_hash` module the function is, if it's one.
pub(crate) fn tree_hash_function(function: &FunctionSymbol) -> Option<TreeHashFunction> {
    let name = function.name.as_ref()?;

    if !matches!(&name.srcloc()?.source.kind, SourceKind::Std(path) if path == "tree_hash.rue") {
        return None;
    }

    match name.text() {
        "tree_hash" => Some(TreeHashFunction::TreeHash),
        "tree_hash_atom" => Some(TreeHashFunction::Atom),
        "tree_hash_pair" => Some(TreeHashFunction::Pair),
        _ => None,
    }
}

/// The code for the value that's hashed, with pairs written as `(first, rest)`.
fn tree_text(db: &Database, tree: &Tree) -> Option<String> {
    match tree {
        Tree::Value(value) => text_at(db, *value, Position::Whole),
        Tree::Pair(first, rest) => Some(format!(
            "({}, {})",
            tree_text(db, first)?,
            tree_text(db, rest)?
        )),
    }
}

/// Whether the builtin's name refers to it in the scope of the node, looking it up in that scope
/// and each enclosing one, as the compiler does. A scope whose enclosing scopes aren't known, or a
/// name that refers to anything else, means it doesn't.
fn names_builtin(db: &Database, hir: HirId, builtin: Builtin) -> bool {
    let name = builtin.to_string();
    let mut scope = db.hir_scope(hir);

    while let Some(id) = scope {
        if let Some(symbol) = db.scope(id).symbol(&name) {
            return matches!(db.symbol(symbol), Symbol::Builtin(found) if *found == builtin);
        }

        scope = db.scope(id).parent();
    }

    false
}
