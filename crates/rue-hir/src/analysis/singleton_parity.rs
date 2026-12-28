//! Finds a layer that continues its coin's lineage with the odd output, where the rules that keep
//! the lineage to one coin aren't all there.
//!
//! A singleton is a coin with a lineage: each spend creates the one coin that continues it, and
//! every such coin can prove that its parent was the one before it. The layer that does this runs
//! an inner puzzle and wraps a coin that the inner puzzle creates in its own puzzle hash. Which
//! one is decided by the amount: the odd output is the next singleton, and even outputs are left
//! as they are. Three rules make that a single coin:
//!
//! 1. only an odd output is wrapped;
//! 2. there's at most one of them in a spend (the layer raises on a second one);
//! 3. the coin's own amount is asserted, and it's odd.
//!
//! The third one is what makes the first two enough. The inner puzzle can create an even coin
//! with the full puzzle hash by itself, which the layer leaves as it is, and that coin's parent is
//! a singleton too. It can't be spent as one only because its amount is even.
//!
//! The analysis starts from the coins that are recreated, which the walk in
//! [`super::solution_taint`] recognizes (`Recreation`), with what that walk knows about each: the
//! values that are asserted to be the coin's own amount on every path that outputs it, and
//! whether its amount is an inner puzzle's. It then evaluates the entrypoint abstractly, one path
//! at a time, and keeps for each path how many of those coins it builds, which values it requires
//! to be odd, and whether it computes a parity at all.
//!
//! **Which layers are judged.** Only one with a parity rule: a path that builds the coin also
//! computes the parity of a `CreateCoin`'s amount (`amount % 2` or `amount & 1`, of the field
//! that's laid out where opcode 51 reads its amount, also in a helper that's given the amount),
//! or the layer wraps a coin of its inner puzzle and computes the parity of the amount that it
//! asserts to be its own. A layer with no parity rule, such as a CAT's, wraps every coin by
//! design. The parity of anything else, such as a merkle path, is no rule.
//!
//! **At most one.** A path through the entrypoint that builds two recreations, or one any number
//! of times, is reported at each of them. A function that calls itself is summarized by what one
//! call of it from outside can build. That's at most one coin if every path through its body
//! calls it at most once and builds at most one, and either no path that builds one calls it
//! again (the odd output is kept in a parameter, and wrapped by the last call), or one of its
//! parameters is a flag: every path that builds a coin requires it to be false and passes `true`
//! on, and every other path passes on `true` or the flag itself. Anything else may build a coin
//! for each call: a function that reaches itself through another one, and one that's used as a
//! value, which whoever is given it can call again.
//!
//! **The own amount.** Every path that builds the coin has to require one of the values that are
//! asserted to be the coin's amount to be odd. This is only asked of a puzzle that checks where
//! its coin comes from, or that computes the parity of its own amount in a layer that wraps: one
//! that does neither lives inside of a singleton, which has the rule.
//!
//! What a path requires is read from `assert`s and from the conditions of the `if`s around it:
//! `a & b` and `a && b` require both, `a | b` and `a || b` require what both sides do, `!a`
//! requires the opposite, and a call of a function whose body is one expression requires what
//! that does of its arguments. A value is odd where `value % 2` or `value & 1` is compared with 0
//! or 1 by `==` or `!=`. What's only evaluated some of the time requires nothing: the right
//! operand of `&&` and `||`, and an argument of an `inline fn`. Neither does what a function
//! that calls itself requires, which is so for one of its calls.
//!
//! Known limits. Silent where there may be harm: a parity that's computed in another way
//! (`divmod`, a shift), or of an amount that isn't read as the field of a `CreateCoin`, makes no
//! parity rule, so the layer isn't judged; an odd output that's left unwrapped (a layer that
//! wraps the output of amount 1, say) isn't found; that an odd output exists at all isn't
//! checked; an own amount that the puzzle knows without the solution isn't checked to be odd; a
//! layer that neither checks its parent nor computes the parity of an amount that it asserts
//! isn't asked for the own amount, though it may be meant to be the top layer; and what
//! `unchecked_recreate` doesn't recognize as a recreation (a puzzle without `#[curried]`
//! markers, a `CreateCoin` that's built by a cast or in a function that's given to a callee from
//! outside of the puzzle) isn't seen at all. Reported where there's none: the count is of the
//! coins that are built, so one that's built and dropped counts, and so does a coin for another
//! puzzle whose hash is computed from a `#[curried]` value; a limit that's kept in another way
//! than the two shapes (a count that's compared at the end, a flag in a struct, a tuple or the
//! state of a fold, a flag that's compared with `false`); a parity that's compared in another
//! way (`value & 1 > 0`, a bit that's cast to `Bool`); a check of the own amount inside of a
//! function that calls itself, or behind more than a few bindings; an asserted amount that an
//! `if` chooses, or that's asserted by an id that's hashed with `sha256` instead of `coinid`,
//! which isn't known to be asserted as it is. Two coins that are the same value aren't counted
//! twice: the chain rejects a spend that creates one coin twice.

use std::collections::{BTreeSet, HashMap, HashSet};
use std::rc::Rc;

use num_bigint::BigInt;
use rue_diagnostic::SrcLoc;

use super::solution_taint::{
    CREATE_COIN, RecreateKind, Recreation, SECOND_ARGUMENT, field_paths, is_std_tree_hash,
    value_type, variant_opcode,
};
use crate::{
    BinaryOp, Block, Database, FieldKind, FunctionCall, FunctionKind, FunctionSymbol, Hir, HirId,
    Statement, Symbol, SymbolId, UnaryOp,
};

/// How many nodes are evaluated before the analysis gives up.
const STEP_BUDGET: usize = 200_000;

/// How many paths are kept apart before they're merged into one that holds what all of them do.
const PATH_CAP: usize = 256;

/// How far a value is followed through bindings, casts and calls to find what it is.
const FOLLOW_DEPTH: usize = 32;

/// Which rule isn't there.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum ParityRule {
    /// Nothing shows that at most one coin continues the lineage in a spend.
    Successor,
    /// The coin's own amount isn't asserted and required to be odd on every path that continues
    /// the lineage.
    OwnAmount,
}

/// A `CreateCoin` that continues the coin's lineage with the odd output, without one of the
/// rules that keep the lineage to one coin.
#[derive(Debug, Clone)]
pub struct SingletonParity {
    /// The name of the condition variant, such as `CreateCoin`.
    pub condition: String,
    pub kind: RecreateKind,
    pub rule: ParityRule,
    /// For [`ParityRule::OwnAmount`], the values from the solution that are asserted to be the
    /// coin's amount where the coin is created, none of which is required to be odd: each
    /// entrypoint parameter and the path from it to the value. Empty if nothing is asserted.
    pub amounts: Vec<(SymbolId, Vec<String>)>,
    /// Where the condition is constructed.
    pub srcloc: SrcLoc,
}

/// A value by where it comes from: a parameter and the fields that are read from it.
type Root = (SymbolId, Vec<String>);

/// What a function passes for one of its parameters when it calls itself.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
enum Passed {
    True,
    Same,
    Other,
}

/// What one path through some code does.
#[derive(Debug, Clone, Default, PartialEq, Eq, Hash)]
struct Path {
    /// The recreations that it builds, one entry for each time, sorted.
    sites: Vec<usize>,
    /// Whether it may build them any number of times.
    unbounded: bool,
    /// The values that it requires to be odd.
    odd: BTreeSet<Root>,
    /// The values whose parity it computes.
    tested: BTreeSet<Root>,
    /// Whether it computes the parity of a `CreateCoin`'s amount.
    coin_parity: bool,
    /// The parameters that it requires to be false.
    falsy: BTreeSet<SymbolId>,
    /// The calls of the function that's being evaluated to itself: what each passes for every
    /// parameter.
    calls: Vec<Vec<Passed>>,
}

impl Path {
    fn then(&self, next: &Self) -> Self {
        let mut sites = self.sites.clone();
        sites.extend(&next.sites);
        sites.sort_unstable();
        // Two of one are as bad as any number of it
        let mut kept: Vec<usize> = Vec::new();
        for site in sites {
            if kept.iter().filter(|other| **other == site).count() < 2 {
                kept.push(site);
            }
        }
        let sites = kept;
        let mut calls = self.calls.clone();
        calls.extend(next.calls.iter().cloned());
        calls.truncate(3);
        Self {
            sites,
            unbounded: self.unbounded || next.unbounded,
            odd: self.odd.union(&next.odd).cloned().collect(),
            tested: self.tested.union(&next.tested).cloned().collect(),
            coin_parity: self.coin_parity || next.coin_parity,
            falsy: self.falsy.union(&next.falsy).copied().collect(),
            calls,
        }
    }

    fn require(&mut self, facts: &Facts) {
        self.odd.extend(facts.odd.iter().cloned());
        self.falsy.extend(facts.falsy.iter().copied());
    }
}

/// What holds where a condition is true, or where it's false.
#[derive(Debug, Clone, Default)]
struct Facts {
    odd: BTreeSet<Root>,
    falsy: BTreeSet<SymbolId>,
}

impl Facts {
    fn both(mut self, other: Self) -> Self {
        self.odd.extend(other.odd);
        self.falsy.extend(other.falsy);
        self
    }

    fn either(self, other: &Self) -> Self {
        Self {
            odd: self.odd.intersection(&other.odd).cloned().collect(),
            falsy: self.falsy.intersection(&other.falsy).copied().collect(),
        }
    }
}

/// The paths through some code: those that reach its end, and those that return from the
/// function before that. A path that raises is in neither, since it outputs nothing.
#[derive(Debug, Clone, Default)]
struct Flow {
    paths: Vec<Path>,
    returned: Vec<Path>,
}

impl Flow {
    fn one() -> Self {
        Self::of(Path::default())
    }

    fn of(path: Path) -> Self {
        Self {
            paths: vec![path],
            returned: Vec::new(),
        }
    }

    fn then(self, next: &Self) -> Self {
        let mut paths = Vec::new();
        let mut returned = self.returned;
        for path in &self.paths {
            paths.extend(next.paths.iter().map(|after| path.then(after)));
            returned.extend(next.returned.iter().map(|after| path.then(after)));
        }
        Self {
            paths: merged(paths),
            returned: merged(returned),
        }
    }

    fn or(mut self, other: Self) -> Self {
        self.paths.extend(other.paths);
        self.returned.extend(other.returned);
        Self {
            paths: merged(self.paths),
            returned: merged(self.returned),
        }
    }

    fn require(mut self, facts: &Facts) -> Self {
        for path in self.paths.iter_mut().chain(&mut self.returned) {
            path.require(facts);
        }
        self
    }

    /// The same paths for code that may not be evaluated: what it requires doesn't hold where
    /// it isn't, and what it builds may still be built.
    fn optional(mut self) -> Self {
        for path in self.paths.iter_mut().chain(&mut self.returned) {
            path.odd.clear();
            path.falsy.clear();
        }
        Self {
            paths: merged(self.paths),
            returned: merged(self.returned),
        }
    }
}

/// The paths without those that are the same. Once there are too many, those that build and
/// call the same are merged into one that requires what all of them do, which loses nothing
/// about how many coins are built. If that's still too many, they're all merged into one path
/// that builds what any of them does, any number of times.
fn merged(paths: Vec<Path>) -> Vec<Path> {
    let mut seen = HashSet::new();
    let mut distinct: Vec<Path> = Vec::new();
    for path in paths {
        if seen.insert(path.clone()) {
            distinct.push(path);
        }
    }
    if distinct.len() <= PATH_CAP {
        return distinct;
    }
    let mut groups: Vec<Path> = Vec::new();
    for path in distinct {
        let group = groups.iter_mut().find(|group| {
            group.sites == path.sites
                && group.unbounded == path.unbounded
                && group.calls == path.calls
        });
        match group {
            Some(group) => {
                group.odd = group.odd.intersection(&path.odd).cloned().collect();
                group.falsy = group.falsy.intersection(&path.falsy).copied().collect();
                group.tested.extend(path.tested);
                group.coin_parity |= path.coin_parity;
            }
            None => groups.push(path),
        }
    }
    if groups.len() <= PATH_CAP {
        return groups;
    }
    let mut all = groups[0].clone();
    for path in &groups[1..] {
        all.sites.extend(&path.sites);
        all.odd = all.odd.intersection(&path.odd).cloned().collect();
        all.falsy = all.falsy.intersection(&path.falsy).copied().collect();
        all.tested.extend(path.tested.iter().cloned());
        all.coin_parity |= path.coin_parity;
        all.calls.extend(path.calls.iter().cloned());
    }
    all.sites.sort_unstable();
    all.sites.dedup();
    all.unbounded = true;
    all.calls.truncate(3);
    vec![all]
}

/// The recreations of a singleton-style layer that lack a rule, in source order, and whether a
/// step budget ran out before they were all judged. `incomplete` says that the walk that finds
/// the recreations ran out of its own: some may be missing, which matters if the function
/// computes the parity of a `CreateCoin`'s amount at all.
pub(super) fn singleton_parities(
    db: &mut Database,
    entrypoint: SymbolId,
    recreations: &[Recreation],
    lineage: bool,
    incomplete: bool,
) -> (Vec<SingletonParity>, bool) {
    // Nothing is recreated in most programs
    if recreations.is_empty() && !incomplete {
        return (Vec::new(), false);
    }
    let mut analysis = Analysis {
        db,
        sites: recreations
            .iter()
            .enumerate()
            .map(|(index, recreation)| (recreation.hir, index))
            .collect(),
        stack: Vec::new(),
        summaries: HashMap::new(),
        reentered: HashSet::new(),
        open_cycle: None,
        following: Vec::new(),
        coin_parity: false,
        steps: 0,
        exceeded: false,
    };
    let paths = analysis.summary(entrypoint);
    if analysis.exceeded {
        return (Vec::new(), true);
    }
    let incomplete = incomplete && analysis.coin_parity;

    let mut findings: Vec<SingletonParity> = Vec::new();
    for (index, recreation) in recreations.iter().enumerate() {
        let building: Vec<&Path> = paths
            .iter()
            .filter(|path| path.sites.contains(&index))
            .collect();
        let own: BTreeSet<Root> = recreation.own_amounts.iter().cloned().collect();
        // The parity of its own amount is a rule about which coin continues the lineage only
        // for a layer that wraps a coin of its inner puzzle: a vault that takes even amounts
        // creates the one coin that it computes
        let tests_own = recreation.wraps
            && building
                .iter()
                .any(|path| path.tested.intersection(&own).next().is_some());
        // Only a layer that has a parity rule is judged by the others
        if !tests_own && !building.iter().any(|path| path.coin_parity) {
            continue;
        }
        let mut report = |rule: ParityRule, amounts: Vec<(SymbolId, Vec<String>)>| {
            findings.push(SingletonParity {
                condition: recreation.condition.clone(),
                kind: recreation.kind,
                rule,
                amounts,
                srcloc: recreation.srcloc.clone(),
            });
        };
        if building
            .iter()
            .any(|path| path.unbounded || path.sites.len() > 1)
        {
            report(ParityRule::Successor, Vec::new());
        }
        // A layer that doesn't check where its coin comes from, and has no rule about its own
        // amount, is one that lives inside of a singleton, which has the rule
        if (lineage || tests_own)
            && !recreation.known_amount
            && building
                .iter()
                .any(|path| path.odd.intersection(&own).next().is_none())
        {
            report(ParityRule::OwnAmount, recreation.own_amounts.clone());
        }
    }
    findings.sort_by_key(|finding| {
        (
            format!("{:?}", finding.srcloc.source.kind),
            finding.srcloc.span.start,
            finding.rule,
        )
    });
    (findings, incomplete)
}

struct Analysis<'a> {
    db: &'a mut Database,
    /// The recreations, by the struct initializer that builds each.
    sites: HashMap<HirId, usize>,
    /// The functions whose bodies are being evaluated, innermost last.
    stack: Vec<SymbolId>,
    /// What a call of each function from outside of it does, with the values that it requires to
    /// be odd named by its own parameters.
    summaries: HashMap<SymbolId, Rc<Vec<Path>>>,
    /// The functions that are reached again from inside of another function that they call.
    reentered: HashSet<SymbolId>,
    /// The outermost function on the stack that's reached again that way, while it's still
    /// being evaluated: what the functions inside of it do isn't complete until it is.
    open_cycle: Option<usize>,
    /// The functions whose bodies a condition is being read through.
    following: Vec<SymbolId>,
    /// Whether the parity of a `CreateCoin`'s amount is computed anywhere.
    coin_parity: bool,
    steps: usize,
    exceeded: bool,
}

impl Analysis<'_> {
    /// What a call of the function from outside of it does.
    fn summary(&mut self, symbol: SymbolId) -> Rc<Vec<Path>> {
        if let Some(summary) = self.summaries.get(&symbol) {
            return summary.clone();
        }
        let Symbol::Function(function) = self.db.symbol(symbol).clone() else {
            return Rc::new(vec![Path::default()]);
        };
        let depth = self.stack.len();
        self.stack.push(symbol);
        let flow = self.walk(function.body);
        self.stack.pop();
        let mut raw = flow.paths;
        raw.extend(flow.returned);
        let summary = Rc::new(self.summarize(symbol, &function, merged(raw)));
        match self.open_cycle {
            // Inside of a function that's reached again: what this one does there isn't what it
            // does when it's called from somewhere else
            Some(open) if open < depth => {}
            Some(_) => {
                self.open_cycle = None;
                self.summaries.insert(symbol, summary.clone());
            }
            None => {
                self.summaries.insert(symbol, summary.clone());
            }
        }
        summary
    }

    fn summarize(&self, symbol: SymbolId, function: &FunctionSymbol, raw: Vec<Path>) -> Vec<Path> {
        let recursive = raw.iter().any(|path| !path.calls.is_empty());
        if !recursive && !self.reentered.contains(&symbol) {
            return raw;
        }
        let sites: BTreeSet<usize> = raw
            .iter()
            .flat_map(|path| path.sites.iter().copied())
            .collect();
        // Whether a parity is computed is kept for a function that builds nothing itself: a
        // helper that looks for the odd output has the layer's parity rule, whichever of its
        // calls finds it
        let coin_parity = raw.iter().any(|path| path.coin_parity);
        let tested: BTreeSet<Root> = raw
            .iter()
            .flat_map(|path| path.tested.iter().cloned())
            .collect();
        if sites.is_empty() {
            return vec![Path {
                tested,
                coin_parity,
                ..Path::default()
            }];
        }
        // Each call builds at most one, and calls the function at most once
        let linear = raw
            .iter()
            .all(|path| path.calls.len() <= 1 && path.sites.len() <= 1 && !path.unbounded);
        // Only the last call builds one
        let last = raw
            .iter()
            .all(|path| path.sites.is_empty() || path.calls.is_empty());
        // A flag that's false where one is built, and true from there on
        let flagged = function
            .fixed_parameters()
            .iter()
            .enumerate()
            .any(|(index, parameter)| {
                raw.iter().all(|path| {
                    let builds = !path.sites.is_empty();
                    (!builds || path.falsy.contains(parameter))
                        && path.calls.iter().all(|call| match call.get(index) {
                            Some(Passed::True) => true,
                            Some(Passed::Same) => !builds,
                            Some(Passed::Other) | None => false,
                        })
                })
            });
        let mut summary = vec![Path::default()];
        if !self.reentered.contains(&symbol) && linear && (last || flagged) {
            summary.extend(sites.into_iter().map(|site| Path {
                sites: vec![site],
                tested: tested.clone(),
                coin_parity,
                ..Path::default()
            }));
        } else {
            summary.push(Path {
                sites: sites.into_iter().collect(),
                unbounded: true,
                tested,
                coin_parity,
                ..Path::default()
            });
        }
        summary
    }

    fn walk(&mut self, hir: HirId) -> Flow {
        self.steps += 1;
        if self.steps > STEP_BUDGET {
            self.exceeded = true;
        }
        if self.exceeded {
            return Flow::one();
        }
        // As deep as the program is nested
        rue_types::grow_stack(|| self.walk_inner(hir))
    }

    fn walk_inner(&mut self, hir: HirId) -> Flow {
        let node = self.db.hir(hir).clone();
        match &node {
            Hir::Block(block) => self.block(block),
            Hir::If(condition, then, else_, _) => {
                let condition_flow = self.walk(*condition);
                let when_true = self.implied(*condition, true, FOLLOW_DEPTH);
                let when_false = self.implied(*condition, false, FOLLOW_DEPTH);
                let then = self.walk(*then).require(&when_true);
                let else_ = self.walk(*else_).require(&when_false);
                condition_flow.then(&then.or(else_))
            }
            Hir::Struct(_) => {
                let mut flow = self.children(&node);
                if let Some(&site) = self.sites.get(&hir) {
                    flow = flow.then(&Flow::of(Path {
                        sites: vec![site],
                        ..Path::default()
                    }));
                }
                flow
            }
            Hir::FunctionCall(call) => self.call(call),
            Hir::Reference(symbol) => self.reference(*symbol),
            Hir::Lambda(symbol) | Hir::Program(symbol) => self.given(*symbol),
            // The right operand of `&&` and `||` is only evaluated if the left one doesn't
            // decide, so what it requires isn't required
            Hir::Binary(BinaryOp::And | BinaryOp::Or, left, right) => {
                let left = self.walk(*left);
                let right = self.walk(*right).optional();
                left.then(&right)
            }
            Hir::Binary(op, left, right) => {
                let mut flow = self.children(&node);
                if let Some(value) = self.parity_of(*op, *left, *right) {
                    let coin_parity = self.is_coin_amount(value, FOLLOW_DEPTH);
                    self.coin_parity |= coin_parity;
                    let mut path = Path {
                        coin_parity,
                        ..Path::default()
                    };
                    path.tested.extend(self.root(value, FOLLOW_DEPTH));
                    flow = flow.then(&Flow::of(path));
                }
                flow
            }
            _ => self.children(&node),
        }
    }

    fn children(&mut self, node: &Hir) -> Flow {
        let mut flow = Flow::one();
        for child in node.children() {
            let next = self.walk(child);
            flow = flow.then(&next);
        }
        flow
    }

    fn block(&mut self, block: &Block) -> Flow {
        let mut flow = Flow::one();
        for statement in &block.statements {
            // Nothing after a `return` or a `raise` is evaluated
            if flow.paths.is_empty() {
                return flow;
            }
            let next = self.statement(statement);
            flow = flow.then(&next);
        }
        if !flow.paths.is_empty()
            && let Some(body) = block.body
        {
            let next = self.walk(body);
            flow = flow.then(&next);
        }
        flow
    }

    fn statement(&mut self, statement: &Statement) -> Flow {
        match statement {
            Statement::Let(symbol, _) => match self.db.symbol(*symbol) {
                // An inline binding is evaluated where it's referenced
                Symbol::Binding(binding) if !binding.inline => {
                    let value = binding.value.hir;
                    self.walk(value)
                }
                _ => Flow::one(),
            },
            Statement::Expr(statement) => self.walk(statement.hir),
            Statement::Control(statement) => self.walk(statement.hir),
            Statement::If(statement) => {
                let condition = self.walk(statement.condition);
                let when_true = self.implied(statement.condition, true, FOLLOW_DEPTH);
                let when_false = self.implied(statement.condition, false, FOLLOW_DEPTH);
                let then = self.walk(statement.then).require(&when_true);
                condition.then(&then.or(Flow::one().require(&when_false)))
            }
            Statement::Return(hir, _) => {
                let flow = self.walk(*hir);
                let mut returned = flow.returned;
                returned.extend(flow.paths);
                Flow {
                    paths: Vec::new(),
                    returned: merged(returned),
                }
            }
            Statement::Assert(condition, _, _) => {
                let facts = self.implied(*condition, true, FOLLOW_DEPTH);
                self.walk(*condition).require(&facts)
            }
            Statement::Raise(..) => Flow::default(),
            Statement::Debug(..) => Flow::one(),
        }
    }

    fn reference(&mut self, symbol: SymbolId) -> Flow {
        match self.db.symbol(symbol) {
            Symbol::Binding(binding) if binding.inline => {
                let value = binding.value.hir;
                self.walk(value)
            }
            Symbol::Constant(constant) => {
                let value = constant.value.hir;
                self.walk(value)
            }
            Symbol::Function(_) => self.given(symbol),
            _ => Flow::one(),
        }
    }

    /// A function that's used as a value: whoever is given it can call it any number of times.
    fn given(&mut self, symbol: SymbolId) -> Flow {
        if !self.is_followed(symbol) {
            return Flow::one();
        }
        if let Some(index) = self.stack.iter().position(|open| *open == symbol) {
            return self.reenter(symbol, index);
        }
        let summary = self.summary(symbol);
        let sites: BTreeSet<usize> = summary
            .iter()
            .flat_map(|path| path.sites.iter().copied())
            .collect();
        // A function that's given away without building anything still says whether the puzzle
        // computes a parity, such as one that picks the odd outputs for a callee
        let unbounded = !sites.is_empty();
        Flow::of(Path {
            sites: sites.into_iter().collect(),
            unbounded,
            tested: summary
                .iter()
                .flat_map(|path| path.tested.iter().cloned())
                .collect(),
            coin_parity: summary.iter().any(|path| path.coin_parity),
            ..Path::default()
        })
    }

    /// A function that's reached from inside of itself, other than by calling itself directly:
    /// what it builds, it may build any number of times.
    fn reenter(&mut self, symbol: SymbolId, index: usize) -> Flow {
        self.reentered.insert(symbol);
        self.open_cycle = Some(self.open_cycle.map_or(index, |open| open.min(index)));
        Flow::of(Path {
            unbounded: true,
            ..Path::default()
        })
    }

    fn is_followed(&self, symbol: SymbolId) -> bool {
        matches!(
            self.db.symbol(symbol),
            Symbol::Function(function) if function.kind != FunctionKind::External
        )
    }

    /// The function that a call calls, if it's one whose body can be seen.
    fn callee(&self, mut hir: HirId, depth: usize) -> Option<SymbolId> {
        for _ in 0..depth {
            match self.db.hir(hir) {
                Hir::Cast(inner) => hir = *inner,
                Hir::Lambda(symbol) => return self.is_followed(*symbol).then_some(*symbol),
                Hir::Reference(symbol) => match self.db.symbol(*symbol) {
                    Symbol::Function(_) => return self.is_followed(*symbol).then_some(*symbol),
                    Symbol::Binding(binding) => hir = binding.value.hir,
                    Symbol::Constant(constant) => hir = constant.value.hir,
                    _ => return None,
                },
                _ => return None,
            }
        }
        None
    }

    fn call(&mut self, call: &FunctionCall) -> Flow {
        let callee = self.callee(call.function, FOLLOW_DEPTH);
        let mut flow = if callee.is_some() {
            Flow::one()
        } else {
            self.walk(call.function)
        };
        let function = callee.and_then(|symbol| match self.db.symbol(symbol) {
            Symbol::Function(function) => Some(function.clone()),
            _ => None,
        });
        // An argument of an `inline fn` is evaluated where its parameter is referenced, which
        // may be nowhere. A function that's only hashed isn't called.
        let inline = function
            .as_ref()
            .is_some_and(|function| function.kind == FunctionKind::Inline);
        let hashes = function
            .as_ref()
            .is_some_and(|function| is_std_tree_hash(self.db, function));
        for &arg in &call.args {
            if hashes && self.callee(arg, FOLLOW_DEPTH).is_some() {
                continue;
            }
            let mut next = self.walk(arg);
            if inline {
                next = next.optional();
            }
            flow = flow.then(&next);
        }
        let (Some(symbol), Some(function)) = (callee, function) else {
            return flow;
        };
        let called = if self.stack.last() == Some(&symbol) {
            let passed = function
                .fixed_parameters()
                .iter()
                .enumerate()
                .map(|(index, parameter)| {
                    let arg = call.args.get(index).copied();
                    // The last argument of a call that isn't nil-terminated is spread
                    let spread = !call.nil_terminated && index + 1 >= call.args.len();
                    match arg {
                        Some(arg) if !spread => self.passed(arg, *parameter),
                        _ => Passed::Other,
                    }
                })
                .collect();
            Flow::of(Path {
                calls: vec![passed],
                ..Path::default()
            })
        } else if let Some(index) = self.stack.iter().position(|open| *open == symbol) {
            self.reenter(symbol, index)
        } else {
            let summary = self.summary(symbol);
            let mut paths: Vec<Path> = Vec::new();
            for path in summary.iter() {
                let mut path_in_caller = self.in_caller(path, &function, call);
                // A helper that computes the parity of its parameter computes that of a
                // `CreateCoin`'s amount where it's given one
                for (parameter, fields) in &path.tested {
                    let index = function
                        .fixed_parameters()
                        .iter()
                        .position(|fixed| fixed == parameter);
                    if let Some(index) = index
                        && fields.is_empty()
                        && let Some(&arg) = call.args.get(index)
                        && self.is_coin_amount(arg, FOLLOW_DEPTH)
                    {
                        path_in_caller.coin_parity = true;
                        self.coin_parity = true;
                    }
                }
                paths.push(path_in_caller);
            }
            Flow {
                paths: merged(paths),
                returned: Vec::new(),
            }
        };
        flow.then(&called)
    }

    /// What a function passes for a parameter when it calls itself.
    fn passed(&self, mut arg: HirId, parameter: SymbolId) -> Passed {
        for _ in 0..FOLLOW_DEPTH {
            match self.db.hir(arg) {
                Hir::Cast(inner) => arg = *inner,
                Hir::Const(expr) => arg = expr.value,
                Hir::Bool(true) => return Passed::True,
                _ => break,
            }
        }
        if self.root(arg, FOLLOW_DEPTH) == Some((parameter, Vec::new())) {
            Passed::Same
        } else {
            Passed::Other
        }
    }

    /// A path of a callee, with what it requires named by the caller's values.
    fn in_caller(&self, path: &Path, function: &FunctionSymbol, call: &FunctionCall) -> Path {
        let argument = |root: &Root| self.argument_root(root, function, call);
        Path {
            sites: path.sites.clone(),
            unbounded: path.unbounded,
            odd: path.odd.iter().filter_map(argument).collect(),
            tested: path.tested.iter().filter_map(argument).collect(),
            coin_parity: path.coin_parity,
            falsy: path
                .falsy
                .iter()
                .filter_map(|parameter| {
                    let (root, fields) = argument(&(*parameter, Vec::new()))?;
                    fields.is_empty().then_some(root)
                })
                .collect(),
            calls: Vec::new(),
        }
    }

    /// A value of a callee as the caller names it: what's read from a parameter is read from the
    /// argument. A value that the callee captures is the same one in the caller.
    fn argument_root(
        &self,
        root: &Root,
        function: &FunctionSymbol,
        call: &FunctionCall,
    ) -> Option<Root> {
        let Some(index) = function
            .parameters
            .iter()
            .position(|parameter| *parameter == root.0)
        else {
            return Some(root.clone());
        };
        if index >= function.fixed_parameters().len() {
            return None;
        }
        // The last argument of a call that isn't nil-terminated is spread
        if !call.nil_terminated && index + 1 >= call.args.len() {
            return None;
        }
        let (parameter, mut fields) = self.root(*call.args.get(index)?, FOLLOW_DEPTH)?;
        fields.extend(root.1.iter().cloned());
        Some((parameter, fields))
    }

    /// The parameter that a value is, or is read from, through bindings and casts.
    fn root(&self, hir: HirId, depth: usize) -> Option<Root> {
        if depth == 0 {
            return None;
        }
        match self.db.hir(hir) {
            Hir::Cast(inner) => self.root(*inner, depth - 1),
            Hir::Block(block) if block.statements.is_empty() => self.root(block.body?, depth - 1),
            Hir::Reference(symbol) => match self.db.symbol(*symbol) {
                Symbol::Parameter(_) => Some((*symbol, Vec::new())),
                Symbol::Binding(binding) => self.root(binding.value.hir, depth - 1),
                _ => None,
            },
            Hir::FieldAccess(access) if matches!(access.kind, FieldKind::Path(_)) => {
                let (parameter, mut fields) = self.root(access.value, depth - 1)?;
                fields.push(access.name.clone());
                Some((parameter, fields))
            }
            _ => None,
        }
    }

    /// The value that `value % 2` or `value & 1` computes the parity of.
    fn parity_of(&self, op: BinaryOp, left: HirId, right: HirId) -> Option<HirId> {
        match op {
            BinaryOp::Mod if self.int(right) == Some(BigInt::from(2)) => Some(left),
            BinaryOp::BitwiseAnd if self.int(right) == Some(BigInt::from(1)) => Some(left),
            BinaryOp::BitwiseAnd if self.int(left) == Some(BigInt::from(1)) => Some(right),
            _ => None,
        }
    }

    fn int(&self, mut hir: HirId) -> Option<BigInt> {
        for _ in 0..FOLLOW_DEPTH {
            match self.db.hir(hir) {
                Hir::Cast(inner) => hir = *inner,
                Hir::Const(expr) => hir = expr.value,
                Hir::Int(value) => return Some(value.clone()),
                Hir::Nil => return Some(BigInt::from(0)),
                _ => return None,
            }
        }
        None
    }

    /// Whether a value is the amount of a `CreateCoin`: the field that's laid out where the
    /// opcode reads its second argument, of a struct with the opcode.
    fn is_coin_amount(&mut self, hir: HirId, depth: usize) -> bool {
        if depth == 0 {
            return false;
        }
        match self.db.hir(hir).clone() {
            Hir::Cast(inner) => self.is_coin_amount(inner, depth - 1),
            Hir::Reference(symbol) => match self.db.symbol(symbol) {
                Symbol::Binding(binding) => {
                    let value = binding.value.hir;
                    self.is_coin_amount(value, depth - 1)
                }
                _ => false,
            },
            Hir::FieldAccess(access) => {
                let Some(ty) = value_type(self.db, access.value) else {
                    return false;
                };
                variant_opcode(self.db, ty) == Some(CREATE_COIN)
                    && field_paths(self.db, ty)
                        .get(&access.name)
                        .is_some_and(|path| path[..] == SECOND_ARGUMENT)
            }
            _ => false,
        }
    }

    /// What holds where the condition is true (or false, for `!truth`): the values that are odd,
    /// and the parameters that are false.
    fn implied(&mut self, hir: HirId, truth: bool, depth: usize) -> Facts {
        // A binding that's referenced twice is read twice, so this counts against the budget too
        self.steps += 1;
        if self.steps > STEP_BUDGET {
            self.exceeded = true;
        }
        if depth == 0 || self.exceeded {
            return Facts::default();
        }
        let depth = depth - 1;
        rue_types::grow_stack(|| self.implied_inner(hir, truth, depth))
    }

    fn implied_inner(&mut self, hir: HirId, truth: bool, depth: usize) -> Facts {
        match self.db.hir(hir).clone() {
            Hir::Cast(inner) => self.implied(inner, truth, depth),
            Hir::Const(expr) => self.implied(expr.value, truth, depth),
            // A block that only binds values is what its body is
            Hir::Block(block)
                if block
                    .statements
                    .iter()
                    .all(|statement| matches!(statement, Statement::Let(..))) =>
            {
                match block.body {
                    Some(body) => self.implied(body, truth, depth),
                    None => Facts::default(),
                }
            }
            Hir::Reference(symbol) => match self.db.symbol(symbol) {
                Symbol::Binding(binding) => {
                    let value = binding.value.hir;
                    self.implied(value, truth, depth)
                }
                Symbol::Parameter(_) if !truth => Facts {
                    falsy: BTreeSet::from([symbol]),
                    ..Facts::default()
                },
                _ => Facts::default(),
            },
            Hir::Unary(UnaryOp::Not, inner) => self.implied(inner, !truth, depth),
            Hir::Binary(
                op @ (BinaryOp::And | BinaryOp::All | BinaryOp::Or | BinaryOp::Any),
                a,
                b,
            ) => {
                let left = self.implied(a, truth, depth);
                let right = self.implied(b, truth, depth);
                // A conjunction that's true, like a disjunction that's false, says something
                // about both sides
                if matches!(op, BinaryOp::And | BinaryOp::All) == truth {
                    left.both(right)
                } else {
                    left.either(&right)
                }
            }
            Hir::Binary(op @ (BinaryOp::Eq | BinaryOp::Ne), a, b) => {
                let Some((value, bit)) = self
                    .parity_bit(a, b, depth)
                    .or_else(|| self.parity_bit(b, a, depth))
                else {
                    return Facts::default();
                };
                // `value % 2 == 1` and `value % 2 != 0` where they're true, `value % 2 == 0`
                // and `value % 2 != 1` where they're false
                let odd = ((op == BinaryOp::Eq) == bit) == truth;
                match self.root(value, FOLLOW_DEPTH) {
                    Some(root) if odd => Facts {
                        odd: BTreeSet::from([root]),
                        ..Facts::default()
                    },
                    _ => Facts::default(),
                }
            }
            Hir::If(condition, then, else_, _) => {
                let then = self
                    .implied(condition, true, depth)
                    .both(self.implied(then, truth, depth));
                let else_ = self
                    .implied(condition, false, depth)
                    .both(self.implied(else_, truth, depth));
                then.either(&else_)
            }
            Hir::FunctionCall(call) => {
                let Some(symbol) = self.callee(call.function, FOLLOW_DEPTH) else {
                    return Facts::default();
                };
                // A function that calls itself says something else for each call
                if self.following.contains(&symbol) || self.stack.contains(&symbol) {
                    return Facts::default();
                }
                let Symbol::Function(function) = self.db.symbol(symbol).clone() else {
                    return Facts::default();
                };
                self.following.push(symbol);
                let facts = self.implied(function.body, truth, depth);
                self.following.pop();
                Facts {
                    odd: facts
                        .odd
                        .iter()
                        .filter_map(|root| self.argument_root(root, &function, &call))
                        .collect(),
                    falsy: facts
                        .falsy
                        .iter()
                        .filter_map(|parameter| {
                            let (root, fields) =
                                self.argument_root(&(*parameter, Vec::new()), &function, &call)?;
                            fields.is_empty().then_some(root)
                        })
                        .collect(),
                }
            }
            _ => Facts::default(),
        }
    }

    /// The value whose parity `bits` is (`value % 2` or `value & 1`, through bindings and casts),
    /// compared with a `bit` that's 0 or 1: the value, and whether the bit is 1.
    fn parity_bit(&self, mut bits: HirId, bit: HirId, depth: usize) -> Option<(HirId, bool)> {
        let bit = self.int(bit)?;
        let bit = if bit == BigInt::from(1) {
            true
        } else if bit == BigInt::from(0) {
            false
        } else {
            return None;
        };
        for _ in 0..depth {
            match self.db.hir(bits) {
                Hir::Cast(inner) => bits = *inner,
                Hir::Reference(symbol) => match self.db.symbol(*symbol) {
                    Symbol::Binding(binding) => bits = binding.value.hir,
                    _ => return None,
                },
                Hir::Binary(op, left, right) => {
                    return Some((self.parity_of(*op, *left, *right)?, bit));
                }
                _ => return None,
            }
        }
        None
    }
}
