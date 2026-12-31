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
//! that's laid out where opcode 51 reads its amount, also in a helper that's given the amount,
//! by itself or in a struct that's built for it, or through one that returns it, as the value
//! of its body or with a `return`, after no more than bindings), or the layer wraps a coin of
//! its inner puzzle and computes the parity of the amount that it asserts to be its own. The 2 and the 1 can be literals, named constants or the atoms themselves
//! (`0x01 as Int`). A layer with no parity rule, such as a CAT's, wraps every coin by design.
//! The parity of anything else, such as a merkle path, is no rule.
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
//! that does neither lives inside of a singleton, which has the rule. A `CreateCoin` that's
//! reached in more than one way, such as the one in a helper that two branches call, has what's
//! asserted for each of them (`RecreationWalk`), since each of the two spends asserts its own
//! amount. A path is held to the walks that it can be a path of: those whose assertions it
//! builds, all of them. That's every walk for a path that builds no walk's assertions, or that
//! stands for any number of calls.
//!
//! What a path requires is read from `assert`s and from the conditions of the `if`s around it:
//! `a & b` and `a && b` require both, `a | b` and `a || b` require what both sides do, `!a`
//! requires the opposite, `a == true` requires `a`, a literal `false` adds nothing to the other
//! side of an `||` or the other branch of an `if`, and a call of a function whose body is one
//! expression, or returns one, requires what that does of its arguments. A value is odd where
//! `value % 2` or `value & 1` is compared with 0 or 1 by `==` or `!=`. Since `==` compares
//! atoms, the 0 or 1 has to be the atom that the parity is computed as: `0x00` is neither. What's
//! only evaluated some of the time requires nothing: the right operand of `&&` and `||`, and an
//! argument of an `inline fn`. If that code always raises, the path that skips it still goes
//! on. Neither does what a function that calls itself requires, which is so for one of its
//! calls.
//!
//! **Which value is which.** A value is the parameter that it's read from and where it's laid
//! out in it (`Place`): the steps that its reads are compiled to, not the names of the fields.
//! A cast and `unchecked_cast` change nothing about where a value is, so both are looked
//! through, and `(claim as Swapped).amount` is whatever `Swapped` has there, which is another
//! value than `claim.amount` if the two structs order their fields differently. What's read
//! from a tuple, a list or a struct that's written out is the value that was put there. The
//! other walk notes the same steps for the values that it finds asserted
//! (`OwnAmount::position`), and an asserted value without them matches no check.
//!
//! **Bounds.** 200,000 steps, where a node is one step and four pairs of paths are another:
//! where one piece of code follows another, every path through the first is put together with
//! every path through the second, which is what the pass spends its time on. Past the budget
//! the lint says that the function wasn't judged, if the puzzle can have a parity rule. The
//! pass stopped where the budget ran out and doesn't know what comes after that, so this is
//! asked of all the code that the entrypoint reaches, whichever path it's on: whether any of
//! it computes a parity, and any of it reads the amount of a `CreateCoin`, or the puzzle wraps
//! a coin of its inner puzzle (`Analysis::may_have_rule`). A puzzle with neither has nothing
//! that would be judged. 256 paths are kept apart, and 4,096 pairs. Past either, the paths
//! that build, assert and call the same are merged into one that requires what all of them do,
//! which can only lose a check. Where the other walk's budget ran out instead, some
//! recreations may be missing, and the lint says so if a parity of a `CreateCoin`'s amount or
//! of a value that's read from a parameter is computed.
//!
//! Known limits. Silent where there may be harm: a parity rule that isn't recognized, so that
//! the layer isn't judged unless it also computes the parity of its own amount. That's a parity
//! that's computed in another way (`divmod`, a shift, `% 4`, `& 3`, `amount / 2 * 2`, a modulus
//! that's a parameter of a helper, or one that's computed: `1 + 1`, `const { 2 }`, a call), by a
//! function that the layer is given as a value, or of an amount that isn't read as the field of
//! a `CreateCoin` where the parity is computed: one that's negated, chosen by an `if`, read
//! back from a tuple, returned by a helper that returns its argument or that does more than
//! bind values before it returns, or given to a helper as the field of a struct that's built
//! (`check(boxed.inner)`). Also silent: an odd output that's left unwrapped (a layer that wraps
//! the output of amount 1, say) isn't found; that an odd output exists at all isn't checked; an
//! own amount that the puzzle knows without the solution isn't checked to be odd; a layer that
//! neither checks its parent nor computes the parity of an amount that it asserts isn't asked
//! for the own amount, though it may be meant to be the top layer; and what
//! `unchecked_recreate` doesn't recognize as a recreation (a puzzle without `#[curried]`
//! markers, a `CreateCoin` that's built by a cast or in a function that's given to a callee from
//! outside of the puzzle) isn't seen at all.
//!
//! Reported where there's no harm: the count is of the coins that are built, so one that's
//! built and dropped counts, and so does a coin for another puzzle whose hash is computed from a
//! `#[curried]` value; a limit that's kept in another way than the two shapes (a count that's
//! compared at the end, a flag in a struct, a tuple or the state of a fold, a flag that's
//! asserted by `found != true`, or passed on as something else than `true` or itself: a named
//! constant, `!false`, `found == true`, `found || false`); a parity that's compared in another
//! way (`value & 1 > 0`, a bit that's cast to `Bool`, a `match` on it, a check that's compared
//! with `true` by `!=`, a branch that's a named `Bool` constant where a literal `false` would
//! be read); a check of the own amount inside of a function that calls itself, behind more than
//! a few bindings, in a chain of more than 33 operands of `&&` (a condition is read 32 levels
//! deep), of a value with a unary plus (`+my_amount`, which is also not read in the assertion),
//! of a field that a struct update takes over from its base (`next.amount` where `next` is
//! `State { ...state, counter }`: the field of `state` itself is read), or on a path whose
//! other branch returns before the coin is built by another `if` on the same condition (what
//! one condition says about the next isn't followed); an asserted amount, or its assertion,
//! that an `if` chooses, that's built in a function that calls itself, that's read through a
//! cast to another layout (`as`, or `unchecked_cast` of a tuple), that's read by the same names
//! in two layouts of one parameter, or that's asserted by an id that's hashed with `sha256`
//! instead of `coinid`, none of which is known to be asserted as it is; two walks of one
//! recreation that output the same assertion (a helper that checks and asserts its argument,
//! called once for each amount), which aren't told apart, and an assertion that's built before
//! the branches part, which counts for both; a recreation that every path of this pass raises
//! before, which is judged as built on a path that requires nothing, if the pass came by the
//! parity of a `CreateCoin`'s amount before that; and a puzzle that runs out of budget, which
//! is told that it wasn't judged though it has no parity rule, if it computes some parity and
//! reads some `CreateCoin`'s amount or wraps a coin. Two coins that are the same value aren't
//! counted twice: the chain rejects a spend that creates one coin twice.

use std::cell::RefCell;
use std::collections::{BTreeSet, HashMap, HashSet};
use std::rc::Rc;

use num_bigint::BigInt;
use rue_diagnostic::SrcLoc;
use rue_types::{TypeId, TypePath};

use super::solution_taint::{
    CREATE_COIN, RecreateKind, Recreation, SECOND_ARGUMENT, field_paths, is_std_tree_hash,
    is_unchecked_cast, value_type, variant_opcode,
};
use crate::{
    BinaryOp, Block, Database, FieldAccess, FieldKind, FunctionCall, FunctionKind, FunctionSymbol,
    Hir, HirId, Statement, Symbol, SymbolId, UnaryOp,
};

/// How many nodes are evaluated before the analysis gives up.
const STEP_BUDGET: usize = 200_000;

/// How many paths are kept apart before they're merged into one that holds what all of them do.
const PATH_CAP: usize = 256;

/// How many pairs of paths are put together where one piece of code follows another. Past that,
/// the paths of each are merged first, down to `SIDE_CAP`.
const PAIR_CAP: usize = 4096;

/// How many paths each of two pieces of code keeps where their pairs are too many.
const SIDE_CAP: usize = 64;

/// How many pairs of paths cost as much as one node, for the step budget.
const PAIRS_PER_STEP: usize = 4;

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

/// A value by where it comes from: a parameter and the steps from its value to where the value
/// is laid out in it. Not the names of the fields that are read: a cast gives the same name to
/// another part of the value, and two reads are of one value only if they end in the same place.
type Place = (SymbolId, Vec<TypePath>);

/// A place, as its index in `Analysis::places`: the paths hold sets of them, which are copied
/// and compared all the time, and the steps into a wide struct are long.
type Root = u32;

/// Where each field of a struct type is laid out, by the name of the field.
type FieldPaths = Rc<HashMap<String, Vec<TypePath>>>;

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
    /// The assertions of the coin's own amount that it builds (see `Analysis::assertions`).
    asserts: BTreeSet<usize>,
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
            odd: self.odd.union(&next.odd).copied().collect(),
            tested: self.tested.union(&next.tested).copied().collect(),
            coin_parity: self.coin_parity || next.coin_parity,
            asserts: self.asserts.union(&next.asserts).copied().collect(),
            falsy: self.falsy.union(&next.falsy).copied().collect(),
            calls,
        }
    }

    fn require(&mut self, facts: &Facts) {
        self.odd.extend(facts.odd.iter().copied());
        self.falsy.extend(facts.falsy.iter().copied());
    }
}

/// What holds where a condition is true, or where it's false.
#[derive(Debug, Clone, Default)]
struct Facts {
    odd: BTreeSet<Root>,
    falsy: BTreeSet<SymbolId>,
    /// Whether the condition never is what's asked of it, such as a `false` that's asked to be
    /// true. Anything holds where that would be, so it adds nothing to the other side of an
    /// `||`, or to the other branch of an `if`.
    never: bool,
}

impl Facts {
    fn never() -> Self {
        Self {
            never: true,
            ..Self::default()
        }
    }

    fn both(mut self, other: Self) -> Self {
        self.odd.extend(other.odd);
        self.falsy.extend(other.falsy);
        self.never |= other.never;
        self
    }

    fn either(self, other: &Self) -> Self {
        if self.never {
            return other.clone();
        }
        if other.never {
            return self;
        }
        Self {
            odd: self.odd.intersection(&other.odd).copied().collect(),
            falsy: self.falsy.intersection(&other.falsy).copied().collect(),
            never: false,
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

    /// Whether the code does nothing that's kept: its one path reaches the end, having built
    /// and required nothing.
    fn is_one(&self) -> bool {
        self.returned.is_empty() && self.paths.len() == 1 && self.paths[0] == Path::default()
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
    /// it isn't, and what it builds may still be built. Code that always raises leaves no path
    /// of its own, but the one that skips it goes on.
    fn optional(mut self) -> Self {
        for path in self.paths.iter_mut().chain(&mut self.returned) {
            path.odd.clear();
            path.falsy.clear();
        }
        if self.paths.is_empty() {
            self.paths.push(Path::default());
        }
        Self {
            paths: merged(self.paths),
            returned: merged(self.returned),
        }
    }
}

/// The paths without those that are the same, and no more than `PATH_CAP` of them.
fn merged(paths: Vec<Path>) -> Vec<Path> {
    reduced(paths, PATH_CAP)
}

/// The paths without those that are the same. Once there are more than the cap, those that
/// build, assert and call the same are merged into one that requires what all of them do, which
/// loses nothing about how many coins are built. If that's still too many, they're all merged
/// into one path that builds what any of them does, any number of times.
fn reduced(paths: Vec<Path>, cap: usize) -> Vec<Path> {
    let mut seen = HashSet::new();
    let mut distinct: Vec<Path> = Vec::new();
    for path in paths {
        if seen.insert(path.clone()) {
            distinct.push(path);
        }
    }
    if distinct.len() <= cap {
        return distinct;
    }
    let mut groups: Vec<Path> = Vec::new();
    for path in distinct {
        let group = groups.iter_mut().find(|group| {
            group.sites == path.sites
                && group.unbounded == path.unbounded
                && group.asserts == path.asserts
                && group.calls == path.calls
        });
        match group {
            Some(group) => {
                group.odd = group.odd.intersection(&path.odd).copied().collect();
                group.falsy = group.falsy.intersection(&path.falsy).copied().collect();
                group.tested.extend(path.tested);
                group.coin_parity |= path.coin_parity;
            }
            None => groups.push(path),
        }
    }
    if groups.len() <= cap {
        return groups;
    }
    let mut all = groups[0].clone();
    for path in &groups[1..] {
        all.sites.extend(&path.sites);
        all.odd = all.odd.intersection(&path.odd).copied().collect();
        all.falsy = all.falsy.intersection(&path.falsy).copied().collect();
        all.tested.extend(path.tested.iter().copied());
        all.coin_parity |= path.coin_parity;
        all.asserts.extend(path.asserts.iter().copied());
        all.calls.extend(path.calls.iter().cloned());
    }
    all.sites.sort_unstable();
    all.sites.dedup();
    all.unbounded = true;
    all.calls.truncate(3);
    vec![all]
}

/// The value of a block that only binds values: its body, or what its last statement returns.
fn block_value(block: &Block) -> Option<HirId> {
    let (value, bindings) = match (block.body, block.statements.split_last()) {
        (Some(body), _) => (body, &block.statements[..]),
        (None, Some((Statement::Return(value, _), bindings))) => (*value, bindings),
        (None, _) => return None,
    };
    bindings
        .iter()
        .all(|statement| matches!(statement, Statement::Let(..)))
        .then_some(value)
}

/// The recreations of a singleton-style layer that lack a rule, in source order, and whether a
/// step budget ran out before they were all judged. `incomplete` says that the walk that finds
/// the recreations ran out of its own: some may be missing, which matters if the function
/// computes a parity that can be a rule at all, of a `CreateCoin`'s amount or of a value
/// that's read from a parameter, which may be the own amount of a layer that wraps.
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
        assertions: recreations
            .iter()
            .flat_map(|recreation| &recreation.walks)
            .flat_map(|walk| walk.assertions.iter().copied())
            .collect::<BTreeSet<HirId>>()
            .into_iter()
            .enumerate()
            .map(|(index, hir)| (hir, index))
            .collect(),
        places: Vec::new(),
        roots: HashMap::new(),
        stack: Vec::new(),
        summaries: HashMap::new(),
        reentered: HashSet::new(),
        open_cycle: None,
        following: Vec::new(),
        coin_parity: false,
        parity: false,
        fields: RefCell::new(HashMap::new()),
        steps: 0,
        exceeded: false,
    };
    let paths = analysis.summary(entrypoint);
    if analysis.exceeded {
        // The pass stopped where its budget ran out, so it doesn't know what the rest of the
        // puzzle computes. That's only worth saying of a puzzle that can have a parity rule
        let wraps = incomplete || recreations.iter().any(|recreation| recreation.wraps);
        return (Vec::new(), analysis.may_have_rule(entrypoint, wraps));
    }
    // A recreation that's missing may be one that the layer wraps, whose rule can be the parity
    // of its own amount
    let incomplete = incomplete && (analysis.coin_parity || analysis.parity);

    let mut findings: Vec<SingletonParity> = Vec::new();
    for (index, recreation) in recreations.iter().enumerate() {
        let mut building: Vec<&Path> = paths
            .iter()
            .filter(|path| path.sites.contains(&index))
            .collect();
        // A recreation that the other walk outputs is built on some path. If this one found
        // none, every path that it follows raises before it gets there, or it lost the path, and
        // nothing is known about the coin: it's judged as built once on a path that requires
        // nothing, in a layer that has a parity rule if the pass came by one
        let unseen = Path {
            sites: vec![index],
            coin_parity: analysis.coin_parity,
            ..Path::default()
        };
        if building.is_empty() {
            building.push(&unseen);
        }
        // What each walk of the recreation asserts, by place. An asserted value that isn't
        // known to be laid out anywhere is one that no check is known to be of, and a place
        // that the pass never came by is one that no path says anything about.
        let walks: Vec<(BTreeSet<Root>, BTreeSet<usize>)> = recreation
            .walks
            .iter()
            .map(|walk| {
                let own = walk
                    .own_amounts
                    .iter()
                    .filter_map(|amount| {
                        let place = (amount.parameter, amount.position.clone()?);
                        analysis.roots.get(&place).copied()
                    })
                    .collect();
                let assertions = walk
                    .assertions
                    .iter()
                    .filter_map(|hir| analysis.assertions.get(hir).copied())
                    .collect();
                (own, assertions)
            })
            .collect();
        // The parity of its own amount is a rule about which coin continues the lineage only
        // for a layer that wraps a coin of its inner puzzle: a vault that takes even amounts
        // creates the one coin that it computes
        let tests_own = recreation.wraps
            && building.iter().any(|path| {
                walks
                    .iter()
                    .any(|(own, _)| path.tested.intersection(own).next().is_some())
            });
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
        if !(lineage || tests_own) {
            continue;
        }
        // Every path has to require what's asserted in each walk that it can be a path of: one
        // whose assertions it all builds. Which those are isn't known for a path that stands
        // for any number of calls, so that one can be a path of any walk, and so can one that
        // builds no walk's assertions, which is a path that this pass didn't follow as the
        // other one did.
        let mut unchecked: Vec<usize> = Vec::new();
        for path in &building {
            let of_walk =
                |index: &usize| !path.unbounded && walks[*index].1.is_subset(&path.asserts);
            let mut of: Vec<usize> = (0..walks.len()).filter(of_walk).collect();
            if of.is_empty() {
                of = (0..walks.len()).collect();
            }
            for index in of {
                let checked = recreation.walks[index].known_amount
                    || path.odd.intersection(&walks[index].0).next().is_some();
                if !checked && !unchecked.contains(&index) {
                    unchecked.push(index);
                }
            }
        }
        if !unchecked.is_empty() {
            unchecked.sort_unstable();
            let mut amounts: Vec<(SymbolId, Vec<String>)> = Vec::new();
            for index in unchecked {
                for amount in &recreation.walks[index].own_amounts {
                    let shown = (amount.parameter, amount.path.clone());
                    if !amounts.contains(&shown) {
                        amounts.push(shown);
                    }
                }
            }
            report(ParityRule::OwnAmount, amounts);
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
    /// The assertions of the coin's own amount that tell the walks of a recreation apart (see
    /// `RecreationWalk::assertions`), by the struct initializer that builds each.
    assertions: HashMap<HirId, usize>,
    /// The places that the paths say something about (see `Root`), and the index of each.
    places: Vec<Place>,
    roots: HashMap<Place, Root>,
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
    /// Whether the parity of a value that's read from a parameter is computed anywhere.
    parity: bool,
    /// The layout of each struct type that was asked for (see `Analysis::field_paths`).
    fields: RefCell<HashMap<TypeId, FieldPaths>>,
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

    fn intern(&mut self, place: Place) -> Root {
        if let Some(&root) = self.roots.get(&place) {
            return root;
        }
        let root = u32::try_from(self.places.len()).unwrap_or(u32::MAX);
        self.places.push(place.clone());
        self.roots.insert(place, root);
        root
    }

    /// Where each field of a struct type is laid out. The layout of a wide struct takes a while
    /// to compute, and it's asked for at every read from a struct that's written out.
    fn field_paths(&self, ty: TypeId) -> FieldPaths {
        self.fields
            .borrow_mut()
            .entry(ty)
            .or_insert_with(|| Rc::new(field_paths(self.db, ty)))
            .clone()
    }

    /// Whether a puzzle can have a parity rule, for a pass that ran out of budget and so doesn't
    /// know what the rest of the puzzle computes. A rule takes a parity that's computed
    /// somewhere, and either the amount of a `CreateCoin` that's read somewhere, or a coin of an
    /// inner puzzle that the layer wraps (`wraps`), whose rule can be the parity of the layer's
    /// own amount. This looks at each node that the entrypoint reaches once, whichever path
    /// it's on, so it finds every rule that the pass would have: where it finds none, nothing
    /// would have been judged, and there's nothing to say.
    fn may_have_rule(&mut self, entrypoint: SymbolId, wraps: bool) -> bool {
        let mut parity = false;
        let mut amount = wraps;
        let mut symbols: HashSet<SymbolId> = HashSet::new();
        let mut seen: HashSet<HirId> = HashSet::new();
        let mut open: Vec<HirId> = Vec::new();
        let mut referenced = vec![entrypoint];
        loop {
            // The body of a function and the value of a binding or a constant are stored in
            // their symbols
            for symbol in referenced.drain(..) {
                if !symbols.insert(symbol) {
                    continue;
                }
                match self.db.symbol(symbol) {
                    Symbol::Function(function) => open.push(function.body),
                    Symbol::Binding(binding) => open.push(binding.value.hir),
                    Symbol::Constant(constant) => open.push(constant.value.hir),
                    _ => {}
                }
            }
            if parity && amount {
                return true;
            }
            let Some(hir) = open.pop() else {
                return false;
            };
            if !seen.insert(hir) {
                continue;
            }
            let node = self.db.hir(hir).clone();
            match &node {
                Hir::Binary(op, left, right) => {
                    parity |= self.parity_of(*op, *left, *right).is_some();
                }
                Hir::FieldAccess(access) => amount = amount || self.is_amount_field(access),
                Hir::Reference(symbol) | Hir::Lambda(symbol) | Hir::Program(symbol) => {
                    referenced.push(*symbol);
                }
                Hir::Block(block) => {
                    referenced.extend(block.statements.iter().filter_map(
                        |statement| match statement {
                            Statement::Let(symbol, _) => Some(*symbol),
                            _ => None,
                        },
                    ));
                }
                _ => {}
            }
            open.extend(node.children());
        }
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
            .flat_map(|path| path.tested.iter().copied())
            .collect();
        // Which of its calls builds an assertion isn't kept either, so every path may have
        let asserts: BTreeSet<usize> = raw
            .iter()
            .flat_map(|path| path.asserts.iter().copied())
            .collect();
        if sites.is_empty() {
            return vec![Path {
                tested,
                coin_parity,
                asserts,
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
        let mut summary = vec![Path {
            asserts: asserts.clone(),
            ..Path::default()
        }];
        if !self.reentered.contains(&symbol) && linear && (last || flagged) {
            summary.extend(sites.into_iter().map(|site| Path {
                sites: vec![site],
                tested: tested.clone(),
                coin_parity,
                asserts: asserts.clone(),
                ..Path::default()
            }));
        } else {
            summary.push(Path {
                sites: sites.into_iter().collect(),
                unbounded: true,
                tested,
                coin_parity,
                asserts,
                ..Path::default()
            });
        }
        summary
    }

    /// One piece of code after another: every path through the first goes on along every path
    /// through the second, and what returns from the first doesn't get to the second. The pairs
    /// are what the pass spends its time on, so they count against the step budget, and where
    /// there are too many of them the paths of each side are merged first.
    fn then(&mut self, mut flow: Flow, next: &Flow) -> Flow {
        // Most code builds and requires nothing
        if next.is_one() {
            return flow;
        }
        if flow.is_one() {
            return next.clone();
        }
        let fewer;
        let mut next = next;
        if flow.paths.len() * (next.paths.len() + next.returned.len()) > PAIR_CAP {
            flow.paths = reduced(flow.paths, SIDE_CAP);
            fewer = Flow {
                paths: reduced(next.paths.clone(), SIDE_CAP),
                returned: reduced(next.returned.clone(), SIDE_CAP),
            };
            next = &fewer;
        }
        self.steps += flow.paths.len() * (next.paths.len() + next.returned.len()) / PAIRS_PER_STEP;
        if self.steps > STEP_BUDGET {
            self.exceeded = true;
            return flow;
        }
        let mut paths = Vec::new();
        let mut returned = flow.returned;
        for path in &flow.paths {
            paths.extend(next.paths.iter().map(|after| path.then(after)));
            returned.extend(next.returned.iter().map(|after| path.then(after)));
        }
        Flow {
            paths: merged(paths),
            returned: merged(returned),
        }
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
                self.then(condition_flow, &then.or(else_))
            }
            Hir::Struct(_) => {
                let mut flow = self.children(&node);
                if let Some(&site) = self.sites.get(&hir) {
                    let built = Flow::of(Path {
                        sites: vec![site],
                        ..Path::default()
                    });
                    flow = self.then(flow, &built);
                }
                if let Some(&assertion) = self.assertions.get(&hir) {
                    let built = Flow::of(Path {
                        asserts: BTreeSet::from([assertion]),
                        ..Path::default()
                    });
                    flow = self.then(flow, &built);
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
                self.then(left, &right)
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
                    if let Some(place) = self.root(value) {
                        let root = self.intern(place);
                        path.tested.insert(root);
                        self.parity = true;
                    }
                    flow = self.then(flow, &Flow::of(path));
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
            flow = self.then(flow, &next);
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
            flow = self.then(flow, &next);
        }
        if !flow.paths.is_empty()
            && let Some(body) = block.body
        {
            let next = self.walk(body);
            flow = self.then(flow, &next);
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
                self.then(condition, &then.or(Flow::one().require(&when_false)))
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
                .flat_map(|path| path.tested.iter().copied())
                .collect(),
            coin_parity: summary.iter().any(|path| path.coin_parity),
            asserts: summary
                .iter()
                .flat_map(|path| path.asserts.iter().copied())
                .collect(),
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
            flow = self.then(flow, &next);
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
            // Naming each of its paths by the caller's values costs about what a pair does
            self.steps += summary.len() / PAIRS_PER_STEP;
            let mut paths: Vec<Path> = Vec::new();
            for path in summary.iter() {
                let mut path_in_caller = self.in_caller(path, &function, call);
                // A helper that computes the parity of its parameter computes that of a
                // `CreateCoin`'s amount where it's given one
                for &root in &path.tested {
                    let (parameter, steps) = self.places[root as usize].clone();
                    let index = function
                        .fixed_parameters()
                        .iter()
                        .position(|fixed| *fixed == parameter);
                    // The last argument of a call that isn't nil-terminated is spread
                    if let Some(index) = index
                        && (call.nil_terminated || index + 1 < call.args.len())
                        && let Some(&arg) = call.args.get(index)
                        && let Some(value) = self.written_at(arg, &steps, FOLLOW_DEPTH)
                        && self.is_coin_amount(value, FOLLOW_DEPTH)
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
        self.then(flow, &called)
    }

    /// The value that a call of `unchecked_cast` gives another type: like a cast, it's the same
    /// value at run time.
    fn recast(&self, call: &FunctionCall) -> Option<HirId> {
        let symbol = self.callee(call.function, FOLLOW_DEPTH)?;
        let Symbol::Function(function) = self.db.symbol(symbol) else {
            return None;
        };
        match call.args[..] {
            [value] if call.nil_terminated && is_unchecked_cast(self.db, function) => Some(value),
            _ => None,
        }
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
        if self.root(arg) == Some((parameter, Vec::new())) {
            Passed::Same
        } else {
            Passed::Other
        }
    }

    /// A path of a callee, with what it requires named by the caller's values.
    fn in_caller(&mut self, path: &Path, function: &FunctionSymbol, call: &FunctionCall) -> Path {
        Path {
            sites: path.sites.clone(),
            unbounded: path.unbounded,
            odd: self.argument_roots(&path.odd, function, call),
            tested: self.argument_roots(&path.tested, function, call),
            coin_parity: path.coin_parity,
            asserts: path.asserts.clone(),
            falsy: self.argument_flags(&path.falsy, function, call),
            calls: Vec::new(),
        }
    }

    /// The values of a callee as the caller names them (see `argument_place`).
    fn argument_roots(
        &mut self,
        roots: &BTreeSet<Root>,
        function: &FunctionSymbol,
        call: &FunctionCall,
    ) -> BTreeSet<Root> {
        let mut named = BTreeSet::new();
        for &root in roots {
            let place = self.places[root as usize].clone();
            // A value that the callee captures is the same one in the caller
            if !function.parameters.contains(&place.0) {
                named.insert(root);
            } else if let Some(place) = self.argument_place(&place, function, call) {
                named.insert(self.intern(place));
            }
        }
        named
    }

    /// The parameters of a callee that are given parameters of the caller, as those.
    fn argument_flags(
        &self,
        flags: &BTreeSet<SymbolId>,
        function: &FunctionSymbol,
        call: &FunctionCall,
    ) -> BTreeSet<SymbolId> {
        flags
            .iter()
            .filter_map(|parameter| {
                let (root, steps) =
                    self.argument_place(&(*parameter, Vec::new()), function, call)?;
                steps.is_empty().then_some(root)
            })
            .collect()
    }

    /// A value of a callee as the caller names it: what's read from a parameter is read from the
    /// argument. A value that the callee captures is the same one in the caller.
    fn argument_place(
        &self,
        root: &Place,
        function: &FunctionSymbol,
        call: &FunctionCall,
    ) -> Option<Place> {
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
        self.root_at(*call.args.get(index)?, &root.1, FOLLOW_DEPTH)
    }

    /// The parameter that a value is, or is read from, through bindings and casts.
    fn root(&self, hir: HirId) -> Option<Place> {
        self.root_at(hir, &[], FOLLOW_DEPTH)
    }

    /// The same for what's laid out at the steps from a value.
    fn root_at(&self, hir: HirId, steps: &[TypePath], depth: usize) -> Option<Place> {
        let (value, steps) = self.part(hir, steps, depth);
        match self.db.hir(value) {
            Hir::Reference(symbol) if matches!(self.db.symbol(*symbol), Symbol::Parameter(_)) => {
                Some((*symbol, steps))
            }
            _ => None,
        }
    }

    /// What's laid out at the steps from a value, as far as it's written out: the value that
    /// it's read from, and the steps that are left from there. A field access is the steps that
    /// it's compiled to, whatever the field is called; a cast changes nothing about where
    /// anything is; and what's read from a tuple, a list or a struct that's written out is the
    /// value that was put there.
    fn part(&self, mut hir: HirId, steps: &[TypePath], depth: usize) -> (HirId, Vec<TypePath>) {
        let mut steps = steps.to_vec();
        for _ in 0..depth {
            match self.db.hir(hir) {
                Hir::Cast(inner) => hir = *inner,
                Hir::Block(block) if block.statements.is_empty() => match block.body {
                    Some(body) => hir = body,
                    None => break,
                },
                Hir::Reference(symbol) => match self.db.symbol(*symbol) {
                    Symbol::Binding(binding) => hir = binding.value.hir,
                    _ => break,
                },
                Hir::FieldAccess(access) => match &access.kind {
                    FieldKind::Path(field) => {
                        steps.splice(0..0, field.iter().copied());
                        hir = access.value;
                    }
                    FieldKind::Length => break,
                },
                Hir::Unary(UnaryOp::First, inner) => {
                    steps.insert(0, TypePath::First);
                    hir = *inner;
                }
                Hir::Unary(UnaryOp::Rest, inner) => {
                    steps.insert(0, TypePath::Rest);
                    hir = *inner;
                }
                Hir::FunctionCall(call) => match self.recast(call) {
                    Some(value) => hir = value,
                    None => break,
                },
                _ => match self.written_part(hir, &steps) {
                    Some((part, left)) => {
                        hir = part;
                        steps = left.to_vec();
                    }
                    None => break,
                },
            }
        }
        (hir, steps)
    }

    /// The value that's written where the steps lead into a pair, a list or a struct that's
    /// written out, and the steps that are left from it. `None` where they stop short of one
    /// value, or lead into what's taken over from another one (`...base`).
    fn written_part<'s>(
        &self,
        hir: HirId,
        steps: &'s [TypePath],
    ) -> Option<(HirId, &'s [TypePath])> {
        match (self.db.hir(hir), steps) {
            (Hir::Pair(first, _), [TypePath::First, left @ ..]) => Some((*first, left)),
            (Hir::Pair(_, rest), [TypePath::Rest, left @ ..]) => Some((*rest, left)),
            (Hir::List(list), _) => {
                let index = steps
                    .iter()
                    .take_while(|&&step| step == TypePath::Rest)
                    .count();
                // The last item of a list that isn't nil-terminated is the rest of it
                let items = list
                    .items
                    .len()
                    .saturating_sub(usize::from(!list.nil_terminated));
                match &steps[index..] {
                    [TypePath::First, left @ ..] if index < items => {
                        Some((list.items[index], left))
                    }
                    _ => None,
                }
            }
            (Hir::Struct(initializer), _) => {
                let paths = self.field_paths(initializer.ty);
                // A field with no steps to it is all of a struct that has no other
                let alone = initializer.fields.len() == 1 && initializer.tail.is_none();
                initializer.fields.iter().find_map(|field| {
                    let path = paths.get(&field.name)?;
                    let left = steps.strip_prefix(&path[..])?;
                    (alone || !path.is_empty()).then_some((field.value, left))
                })
            }
            _ => None,
        }
    }

    /// The value that's written at the steps into a tuple, a list or a struct that's written
    /// out, through bindings and casts: what a helper reads from a struct that's built for it.
    fn written_at(&self, mut hir: HirId, mut steps: &[TypePath], depth: usize) -> Option<HirId> {
        for _ in 0..depth {
            if steps.is_empty() {
                return Some(hir);
            }
            match self.db.hir(hir) {
                Hir::Cast(inner) => hir = *inner,
                Hir::Reference(symbol) => match self.db.symbol(*symbol) {
                    Symbol::Binding(binding) => hir = binding.value.hir,
                    _ => return None,
                },
                Hir::FunctionCall(call) => hir = self.recast(call)?,
                _ => (hir, steps) = self.written_part(hir, steps)?,
            }
        }
        None
    }

    /// The value that `value % 2` or `value & 1` computes the parity of.
    fn parity_of(&self, op: BinaryOp, left: HirId, right: HirId) -> Option<HirId> {
        match op {
            BinaryOp::Mod if self.int(right, false) == Some(BigInt::from(2)) => Some(left),
            BinaryOp::BitwiseAnd if self.int(right, false) == Some(BigInt::from(1)) => Some(left),
            BinaryOp::BitwiseAnd if self.int(left, false) == Some(BigInt::from(1)) => Some(right),
            _ => None,
        }
    }

    fn bool(&self, mut hir: HirId) -> Option<bool> {
        for _ in 0..FOLLOW_DEPTH {
            match self.db.hir(hir) {
                Hir::Cast(inner) => hir = *inner,
                Hir::Const(expr) => hir = expr.value,
                Hir::Bool(value) => return Some(*value),
                _ => return None,
            }
        }
        None
    }

    /// The integer that a value is known to be. An operator reads any atom as the number that
    /// it encodes, but `==` compares the atoms themselves, so what a parity is compared with
    /// (`exact`) has to be the one atom that the number is computed as: `0x00` is zero to `%`,
    /// and never equal to a parity.
    fn int(&self, mut hir: HirId, exact: bool) -> Option<BigInt> {
        for _ in 0..FOLLOW_DEPTH {
            match self.db.hir(hir) {
                Hir::Cast(inner) => hir = *inner,
                Hir::Const(expr) => hir = expr.value,
                Hir::FunctionCall(call) => hir = self.recast(call)?,
                // A named constant, or a binding of one
                Hir::Reference(symbol) => match self.db.symbol(*symbol) {
                    Symbol::Constant(constant) => hir = constant.value.hir,
                    Symbol::Binding(binding) => hir = binding.value.hir,
                    _ => return None,
                },
                Hir::Int(value) => return Some(value.clone()),
                // The atom that an integer is: `0x01 as Int`
                Hir::Bytes(bytes) => {
                    let value = BigInt::from_signed_bytes_be(bytes);
                    let canonical = if value == BigInt::from(0) {
                        bytes.is_empty()
                    } else {
                        value.to_signed_bytes_be() == *bytes
                    };
                    return (canonical || !exact).then_some(value);
                }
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
            Hir::FieldAccess(access) => self.is_amount_field(&access),
            Hir::Block(block) => {
                block_value(&block).is_some_and(|value| self.is_coin_amount(value, depth - 1))
            }
            Hir::FunctionCall(call) => {
                if let Some(value) = self.recast(&call) {
                    return self.is_coin_amount(value, depth - 1);
                }
                // A helper that returns the amount of a `CreateCoin` that it's given
                let Some(symbol) = self.callee(call.function, FOLLOW_DEPTH) else {
                    return false;
                };
                match self.db.symbol(symbol) {
                    Symbol::Function(function) => {
                        let body = function.body;
                        self.is_coin_amount(body, depth - 1)
                    }
                    _ => false,
                }
            }
            _ => false,
        }
    }

    /// Whether a field access reads the amount of a `CreateCoin` (see `is_coin_amount`).
    fn is_amount_field(&mut self, access: &FieldAccess) -> bool {
        let Some(ty) = value_type(self.db, access.value) else {
            return false;
        };
        variant_opcode(self.db, ty) == Some(CREATE_COIN)
            && self
                .field_paths(ty)
                .get(&access.name)
                .is_some_and(|path| path[..] == SECOND_ARGUMENT)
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
            Hir::Bool(value) if value != truth => Facts::never(),
            Hir::Block(block) => match block_value(&block) {
                Some(value) => self.implied(value, truth, depth),
                None => Facts::default(),
            },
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
                // `condition == true` where it's true is the condition. `==` compares the
                // atoms, and any atom but nil counts as true, so a condition that isn't equal
                // to `true` isn't thereby false, while one that isn't equal to `false` is true.
                for (side, other) in [(a, b), (b, a)] {
                    if let Some(value) = self.bool(side) {
                        let equal = (op == BinaryOp::Eq) == truth;
                        return match (value, equal) {
                            (true, true) | (false, false) => self.implied(other, true, depth),
                            (false, true) => self.implied(other, false, depth),
                            (true, false) => Facts::default(),
                        };
                    }
                }
                let Some((value, bit)) = self
                    .parity_bit(a, b, depth)
                    .or_else(|| self.parity_bit(b, a, depth))
                else {
                    return Facts::default();
                };
                // `value % 2 == 1` and `value % 2 != 0` where they're true, `value % 2 == 0`
                // and `value % 2 != 1` where they're false
                let odd = ((op == BinaryOp::Eq) == bit) == truth;
                match self.root(value) {
                    Some(place) if odd => Facts {
                        odd: BTreeSet::from([self.intern(place)]),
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
                if let Some(value) = self.recast(&call) {
                    return self.implied(value, truth, depth);
                }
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
                    odd: self.argument_roots(&facts.odd, &function, &call),
                    falsy: self.argument_flags(&facts.falsy, &function, &call),
                    never: facts.never,
                }
            }
            _ => Facts::default(),
        }
    }

    /// The value whose parity `bits` is (`value % 2` or `value & 1`, through bindings and casts),
    /// compared with a `bit` that's 0 or 1: the value, and whether the bit is 1.
    fn parity_bit(&self, mut bits: HirId, bit: HirId, depth: usize) -> Option<(HirId, bool)> {
        let bit = self.int(bit, true)?;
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
                Hir::FunctionCall(call) => bits = self.recast(call)?,
                _ => return None,
            }
        }
        None
    }
}
