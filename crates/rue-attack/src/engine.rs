//! The search: run solutions, keep the ones that the chain would accept, and check the properties
//! on those.

use std::{
    collections::{BTreeMap, HashMap, HashSet, hash_map::DefaultHasher},
    hash::{Hash, Hasher},
};

use clvmr::{ClvmFlags, NodePtr, error::EvalErr};
use rue_hir::{Database, Hir, Symbol, SymbolId};

use crate::{
    CoinFacts, Generator, Keys, Pool, Rng, RunFailure, Runner, ShapeId, Shapes, Side, Signature,
    Spend, Value, coin_id, judge, public_keys, puzzle_hash, value::MAX_NESTING,
};

/// How many solutions that were accepted are kept to be changed again.
const CORPUS: usize = 256;

/// How many different spends with the same signatures are kept to compare the next one with.
const GROUP: usize = 16;

/// How many runs are spent on making a breaking solution smaller.
const SHRINK_RUNS: u32 = 400;

/// How many sets of curried values are made up when no example gives one.
const DEPLOYMENTS: usize = 6;

/// How many spends that need no signature are kept for `unsigned`, each of which asserts
/// something else about its coin.
const UNSIGNED: usize = 64;

/// How many spends that need a signature are kept for it, in the same way.
const SIGNED: usize = 256;

/// How many bytes a search keeps of each kind at most, by [`Value::weight`]: the spends that
/// later ones are compared with, by the signatures that they need, the spends that `unsigned`
/// goes by, with and without a signature, and the solutions that are changed again. Together
/// that's 256 MB. The numbers above bound how many are kept of a kind and not how large each
/// is, and an output can be two hundred thousand nodes. Each kind has its own room, so that
/// one doesn't leave another without any. The searches of 20,000 runs on this repository's
/// puzzles keep 57 MB at most by that count, all kinds together. Once a kind has no room, a
/// spend is still compared with the ones that are kept and isn't kept itself, which the
/// report says.
const KEEP_GROUPS: usize = 160 * 1024 * 1024;
const KEEP_SIGNED: usize = 32 * 1024 * 1024;
const KEEP_UNSIGNED: usize = 32 * 1024 * 1024;
const KEEP_CORPUS: usize = 32 * 1024 * 1024;

/// What keeping a spend or a solution takes apart from its values.
const KEPT: usize = 256;

/// The room that's left for what a search keeps of one kind.
#[derive(Debug)]
struct Room {
    left: usize,
    /// Whether something wasn't kept because there was no room for it.
    full: bool,
}

impl Room {
    fn new(bytes: usize) -> Self {
        Self {
            left: bytes,
            full: false,
        }
    }

    /// Takes the room that keeping the values takes, with whatever else is kept with them, or
    /// says that there isn't that much left.
    fn take(&mut self, values: &[&Value], other: usize) -> bool {
        let weight = values
            .iter()
            .fold(KEPT + other, |weight, value| weight + value.weight());
        if weight > self.left {
            self.full = true;
            return false;
        }
        self.left -= weight;
        true
    }

    /// Takes the room for a value that replaces another one, which gives its own back.
    fn replace(&mut self, old: &Value, new: &Value) -> bool {
        let (old, new) = (old.weight(), new.weight());
        if new > self.left + old {
            self.full = true;
            return false;
        }
        self.left = self.left + old - new;
        true
    }
}

/// The room for each kind of what a search keeps.
#[derive(Debug)]
struct Rooms {
    groups: Room,
    signed: Room,
    unsigned: Room,
    corpus: Room,
}

/// A parameter of the entrypoint.
#[derive(Debug, Clone)]
pub struct Parameter {
    pub name: String,
    /// Whether it's marked `#[curried]`: fixed when the coin is created, and not chosen by
    /// whoever provides the solution.
    pub curried: bool,
    pub shape: ShapeId,
}

/// The puzzle that's attacked: its program, and what its arguments look like.
#[derive(Debug, Clone)]
pub struct Target {
    /// The serialized program, as `rue build` writes it.
    pub program: Vec<u8>,
    /// The flags that the program is run with.
    pub flags: ClvmFlags,
    pub parameters: Vec<Parameter>,
    /// Whether the last parameter is a spread one, which takes the rest of the arguments.
    pub spread: bool,
    pub shapes: Shapes,
}

impl Target {
    /// The target for a function that's built as an entrypoint, or `None` if the symbol isn't a
    /// function.
    pub fn new(
        db: &mut Database,
        function: SymbolId,
        program: Vec<u8>,
        flags: ClvmFlags,
    ) -> Option<Self> {
        let Symbol::Function(function) = db.symbol(function).clone() else {
            return None;
        };

        let mut shapes = Shapes::default();
        let mut parameters = Vec::new();

        for (index, &parameter) in function.parameters.iter().enumerate() {
            let Symbol::Parameter(symbol) = db.symbol(parameter).clone() else {
                return None;
            };
            parameters.push(Parameter {
                name: symbol
                    .name
                    .map_or_else(|| format!("#{index}"), |name| name.text().to_string()),
                curried: symbol.curried,
                shape: shapes.lower(db, symbol.ty),
            });
        }

        Some(Self {
            program,
            flags,
            parameters,
            spread: !function.nil_terminated,
            shapes,
        })
    }

    /// Whether the parameters take the same values as the other target's: as many of them, of the
    /// same types ([`Shapes::is_same`]). What they're called and which are curried doesn't matter.
    pub fn has_same_types(&self, other: &Self) -> bool {
        self.spread == other.spread
            && self.parameters.len() == other.parameters.len()
            && self
                .parameters
                .iter()
                .zip(&other.parameters)
                .all(|(left, right)| self.shapes.is_same(left.shape, &other.shapes, right.shape))
    }

    /// How many of the parameters are curried. They come first.
    pub fn curried(&self) -> usize {
        self.parameters
            .iter()
            .take_while(|parameter| parameter.curried)
            .count()
    }

    /// The arguments that the program is run with: the curried values, then the solution.
    pub fn arguments(curried: &[Value], solution: &Value) -> Value {
        Value::list_with_end(curried.iter().cloned(), solution.clone())
    }

    /// The solution with a value for each parameter that isn't curried.
    pub fn solution(&self, mut values: Vec<Value>) -> Value {
        let end = if self.spread {
            values.pop().unwrap_or_else(Value::nil)
        } else {
            Value::nil()
        };
        Value::list_with_end(values, end)
    }

    /// Whether the solution is one that [`Self::solution`] makes of values that match the types
    /// of the parameters ([`Shapes::matches`], which errs on the side of no): a value for each
    /// parameter that isn't curried, and nothing after them.
    pub fn is_typed(&self, solution: &Value) -> bool {
        let parameters = &self.parameters[self.curried()..];
        let mut current = solution;
        for (index, parameter) in parameters.iter().enumerate() {
            if self.spread && index + 1 == parameters.len() {
                return self.shapes.matches(parameter.shape, current);
            }
            let Value::Pair(first, rest) = current else {
                return false;
            };
            if !self.shapes.matches(parameter.shape, first) {
                return false;
            }
            current = rest;
        }
        current.is_nil()
    }

    /// Whether the curried values match the curried parameter types: one value per curried
    /// parameter, each matching its shape.
    pub fn curried_are_typed(&self, curried: &[Value]) -> bool {
        let count = self.curried();
        curried.len() == count
            && curried
                .iter()
                .zip(&self.parameters[..count])
                .all(|(value, parameter)| self.shapes.matches(parameter.shape, value))
    }

    /// Whether a mutation of an accepted solution still matches the declared types. A parameter
    /// whose value is unchanged from the original counts as typed (the original was accepted);
    /// only changed values are checked against their shapes. This avoids the limitation of
    /// [`Shapes::matches`] for function values, which only accepts a quoted value.
    pub fn mutation_is_typed(&self, original: &Value, mutated: &Value) -> bool {
        let parameters = &self.parameters[self.curried()..];
        let (orig_items, orig_end) = original.items();
        let (mut_items, mut_end) = mutated.items();

        for (index, parameter) in parameters.iter().enumerate() {
            if self.spread && index + 1 == parameters.len() {
                // The spread parameter takes the rest of the list
                let orig_rest = Value::list_with_end(
                    orig_items[index.min(orig_items.len())..]
                        .iter()
                        .map(|v| (*v).clone()),
                    orig_end.clone(),
                );
                let mut_rest = Value::list_with_end(
                    mut_items[index.min(mut_items.len())..]
                        .iter()
                        .map(|v| (*v).clone()),
                    mut_end.clone(),
                );
                if orig_rest == mut_rest {
                    continue;
                }
                if !self.shapes.matches(parameter.shape, &mut_rest) {
                    return false;
                }
            } else {
                let orig_value = orig_items.get(index);
                let mut_value = mut_items.get(index);

                match (orig_value, mut_value) {
                    (Some(o), Some(m)) if o == m => {} // Unchanged: counts as typed
                    (Some(_), Some(m)) => {
                        if !self.shapes.matches(parameter.shape, m) {
                            return false;
                        }
                    }
                    (Some(_), None) => return false, // Value removed
                    (None, Some(m)) => {
                        if !self.shapes.matches(parameter.shape, m) {
                            return false;
                        }
                    }
                    (None, None) => {}
                }
            }
        }

        // Nothing after the last parameter (unless spread)
        if !self.spread && mut_items.len() > parameters.len() {
            return false;
        }
        if !self.spread && !mut_end.is_nil() {
            return false;
        }

        true
    }

    /// The curried values and the solution of an argument list, or `None` if it's shorter than
    /// the curried parameters.
    pub fn split(&self, arguments: &Value) -> Option<(Vec<Value>, Value)> {
        let mut curried = Vec::new();
        let mut current = arguments;
        for _ in 0..self.curried() {
            let Value::Pair(first, rest) = current else {
                return None;
            };
            curried.push(first.as_ref().clone());
            current = rest;
        }
        Some((curried, current.clone()))
    }
}

/// Finds the function that an entrypoint symbol refers to, looking through constants that
/// reference or wrap a function.
pub fn entrypoint_function(db: &Database, symbol: SymbolId) -> Option<SymbolId> {
    let mut seen = HashSet::from([symbol]);
    let mut current = symbol;
    loop {
        match db.symbol(current) {
            Symbol::Function(_) => return Some(current),
            Symbol::Constant(constant) => {
                let value = db.without_casts(constant.value.hir);
                let (Hir::Reference(next) | Hir::Lambda(next)) = db.hir(value) else {
                    return None;
                };
                if !seen.insert(*next) {
                    return None;
                }
                current = *next;
            }
            _ => return None,
        }
    }
}

/// A property that's written in Rue: a program that's run with the conditions, the solution and
/// the curried values of each spend that's accepted, and returns whether the property holds.
#[derive(Debug, Clone)]
pub struct Property {
    pub name: String,
    /// The serialized program.
    pub program: Vec<u8>,
}

/// The properties that need no property file.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Builtin {
    /// Two solutions are accepted for the same coin, with the same signatures by keys that
    /// aren't the attacker's, and their conditions differ.
    Malleable,
    /// A spend that needs no signature except by the attacker's own keys asserts what the coin
    /// holds and creates coins that hold more.
    Overspend,
    /// A spend is accepted that needs no signature except by the attacker's own keys, of a
    /// coin that another accepted spend needs one for.
    Unsigned,
}

impl Builtin {
    pub const ALL: [Self; 3] = [Self::Malleable, Self::Overspend, Self::Unsigned];

    pub fn name(self) -> &'static str {
        match self {
            Self::Malleable => "malleable",
            Self::Overspend => "overspend",
            Self::Unsigned => "unsigned",
        }
    }
}

#[derive(Debug, Clone)]
pub struct Config {
    /// What the random choices are made from, so that the same seed finds the same solutions.
    pub seed: u64,
    /// How many solutions are run.
    pub runs: u64,
    /// The most that one run may cost.
    pub max_cost: u64,
    /// The most that all runs together may cost, after which the search stops: what bounds the
    /// time that it takes, whatever the puzzle does with a solution. Reading an output costs
    /// as well, by its size ([`crate::READ_NODE_COST`]). A run that fails counts as what it
    /// had cost when the operator that failed began, and for a signature or a pairing that
    /// doesn't verify also as what that operator costs at least. What another operator did
    /// before it failed doesn't count.
    pub max_total_cost: u64,
    /// Argument lists that the puzzle is known to accept, which the search starts from.
    pub examples: Vec<Value>,
    pub builtins: Vec<Builtin>,
}

/// A solution that breaks a property, and what the puzzle output for it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Witness {
    pub curried: Vec<Value>,
    /// The arguments after the curried ones.
    pub solution: Value,
    pub output: Value,
}

impl Witness {
    /// The arguments to replay it with.
    pub fn arguments(&self) -> Value {
        Target::arguments(&self.curried, &self.solution)
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Finding {
    /// What's wrong, in a sentence.
    pub message: String,
    /// One spend, or the two that are compared.
    pub witnesses: Vec<Witness>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Verdict {
    Broken(Finding),
    /// No solution that was run breaks it.
    Held,
    /// It was checked, and it has nothing to say about this puzzle.
    NotApplicable(&'static str),
    /// It wasn't checked on any spend, so the search says nothing about it.
    NotChecked(&'static str),
}

#[derive(Debug, Clone, Default)]
pub struct Report {
    pub runs: u64,
    /// How many of the runs output conditions that the chain would accept.
    pub accepted: u64,
    /// How many runs were refused, by reason.
    pub refused: BTreeMap<&'static str, u64>,
    /// How many sets of curried values were tried.
    pub deployments: usize,
    pub verdicts: Vec<(String, Verdict)>,
    /// How many times each property of the property file failed to run.
    pub property_errors: BTreeMap<String, u64>,
    /// How many times each property of the property file ran and said whether it holds.
    pub property_checks: BTreeMap<String, u64>,
    /// The examples that aren't accepted, by their index in [`Config::examples`], and why.
    pub examples_refused: Vec<(usize, &'static str)>,
    /// Whether the search stopped before it ran [`Config::runs`] solutions, because the runs
    /// together cost [`Config::max_total_cost`].
    pub out_of_cost: bool,
    /// Whether a spend or a solution wasn't kept, because the search keeps no more than a
    /// number of bytes. Such a spend was compared with the ones that were kept, and later ones
    /// weren't compared with it.
    pub out_of_room: bool,
}

impl Report {
    pub fn broken(&self) -> bool {
        self.verdicts
            .iter()
            .any(|(_, verdict)| matches!(verdict, Verdict::Broken(_)))
    }

    /// Whether a property wasn't checked on any spend: no solution was accepted, or a property
    /// of the property file failed to run on every one that was.
    pub fn unchecked(&self) -> bool {
        self.verdicts
            .iter()
            .any(|(_, verdict)| matches!(verdict, Verdict::NotChecked(_)))
    }
}

/// A spend that the next one with the same signatures is compared with.
#[derive(Debug)]
struct Kept {
    facts: CoinFacts,
    effects: Vec<Value>,
    solution: Value,
    output: Value,
}

/// A spend that `unsigned` goes by, with what it asserts about its coin: one that needs no
/// signature breaks the property if one that needs a signature can be of the same coin.
#[derive(Debug)]
struct Of {
    facts: CoinFacts,
    solution: Value,
    output: Value,
}

/// One coin's worth of the search: the curried values, and what was found with them.
#[derive(Debug)]
struct Deployment {
    curried: Vec<Value>,
    puzzle_hash: [u8; 32],
    /// What the example that the curried values come from asserts about its coin. A spend that
    /// asserts something else is of another coin, which may well be the attacker's own: a
    /// puzzle that names its parent accepts any parent, each for another coin.
    coin: CoinFacts,
    /// The solutions of the examples that haven't been run yet.
    examples: Vec<Value>,
    /// Solutions that were accepted.
    corpus: Vec<Value>,
    /// The hash of every solution that was accepted: a solution can be large, and there can
    /// be as many as there are runs.
    seen: HashSet<u64>,
    /// The spends that were accepted, by the signatures that they need.
    groups: HashMap<Vec<Signature>, Vec<Kept>>,
    /// The accepted spends that need a signature: the first for everything that such spends
    /// assert about their coins.
    signed: Vec<Of>,
    /// The same for the accepted spends that need none.
    unsigned: Vec<Of>,
    /// Whether a spend was accepted that needs a signature, also one that isn't in `signed`.
    needs_signature: bool,
}

impl Deployment {
    /// A spend that needs a signature and was accepted for a coin that the facts can be about.
    fn signed_for(&self, facts: &CoinFacts) -> Option<&Of> {
        self.signed
            .iter()
            .find(|signed| signed.facts.agrees_with(facts, &self.puzzle_hash))
    }
}

#[derive(Debug)]
struct Search<'a> {
    target: &'a Target,
    config: &'a Config,
    runner: Runner,
    program: NodePtr,
    properties: Vec<(String, NodePtr)>,
    generator: Generator<'a>,
    attacker_keys: HashSet<Vec<u8>>,
    keys: Keys,
    rooms: Rooms,
    report: Report,
    findings: HashMap<String, Finding>,
}

/// Searches for solutions that break the properties.
pub fn attack(
    target: &Target,
    properties: &[Property],
    config: &Config,
) -> Result<Report, EvalErr> {
    let mut runner = Runner::new(target.flags, config.max_cost);
    let program = runner.load(&target.program)?;
    let properties = properties
        .iter()
        .map(|property| Ok((property.name.clone(), runner.load(&property.program)?)))
        .collect::<Result<Vec<_>, EvalErr>>()?;

    // The attacker's keys are ones that no example has: a key of an example is the owner's,
    // even if it's one that would have been made up here
    let attacker_keys: Vec<Vec<u8>> = public_keys(101, 16)
        .into_iter()
        .filter(|key| {
            !config
                .examples
                .iter()
                .any(|example| example.atoms().contains(&key.as_slice()))
        })
        .take(4)
        .collect();
    let mut rng = Rng::new(config.seed);

    let mut search = Search {
        target,
        config,
        program,
        properties,
        generator: Generator {
            shapes: &target.shapes,
            pool: Pool {
                hashes: (0..4).map(|_| rng.bytes(32)).collect(),
                attacker_keys: attacker_keys.clone(),
                owner_keys: public_keys(1, 4),
                amounts: vec![1000],
            },
            rng,
            pairs: 0,
        },
        attacker_keys: attacker_keys.into_iter().collect(),
        keys: Keys::default(),
        rooms: Rooms {
            groups: Room::new(KEEP_GROUPS),
            signed: Room::new(KEEP_SIGNED),
            unsigned: Room::new(KEEP_UNSIGNED),
            corpus: Room::new(KEEP_CORPUS),
        },
        runner,
        report: Report::default(),
        findings: HashMap::new(),
    };

    search.run();

    Ok(search.report)
}

impl Search<'_> {
    fn run(&mut self) {
        let mut deployments = self.deployments();
        self.report.deployments = deployments.len();

        let wanted = self.config.builtins.len() + self.properties.len();

        for run in 0..self.config.runs {
            if self.findings.len() == wanted {
                break;
            }
            if self.runner.spent() >= self.config.max_total_cost {
                self.report.out_of_cost = true;
                break;
            }
            let index = (run % deployments.len() as u64) as usize;
            let deployment = &mut deployments[index];
            let solution = self.candidate(deployment);
            self.report.runs += 1;
            self.try_solution(deployment, &solution);
        }

        for deployment in &mut deployments {
            self.finish_unsigned(deployment);
        }

        let Rooms {
            groups,
            signed,
            unsigned,
            corpus,
        } = &self.rooms;
        self.report.out_of_room = groups.full || signed.full || unsigned.full || corpus.full;

        self.verdicts(&deployments);
    }

    /// The coins that are attacked: the one of each example, and made-up sets of curried values
    /// when there are no examples. A puzzle with nothing curried has one set, which is empty.
    fn deployments(&mut self) -> Vec<Deployment> {
        let program_hash = self.runner.tree_hash(self.program);
        let mut deployments: Vec<Deployment> = Vec::new();

        let create = |curried: Vec<Value>, pool: &mut Pool| {
            let puzzle_hash = puzzle_hash(program_hash, &curried);
            // A coin for the solutions to be about: its id and its parts are what a solution
            // has to say to pass an assertion about the coin
            let parent = pool.hashes.first().cloned().unwrap_or_else(|| vec![0; 32]);
            pool.hashes.push(puzzle_hash.to_vec());
            pool.hashes.push(coin_id(&parent, &puzzle_hash, 1000));
            Deployment {
                curried,
                puzzle_hash,
                coin: CoinFacts::default(),
                examples: Vec::new(),
                corpus: Vec::new(),
                seen: HashSet::new(),
                groups: HashMap::new(),
                signed: Vec::new(),
                unsigned: Vec::new(),
                needs_signature: false,
            }
        };

        for (index, example) in self.config.examples.iter().enumerate() {
            // The atoms of an example are worth using again: its hashes, and its amounts
            for atom in example.atoms() {
                if atom.len() == 32 && !self.generator.pool.hashes.iter().any(|hash| hash == atom) {
                    self.generator.pool.hashes.push(atom.to_vec());
                } else if (1..=8).contains(&atom.len())
                    && let Some(number) = crate::value::bytes_int(atom)
                    && !self.generator.pool.amounts.contains(&number)
                {
                    self.generator.pool.amounts.push(number);
                }
            }

            let Some((curried, solution)) = self.target.split(example) else {
                self.report
                    .examples_refused
                    .push((index, "it has fewer arguments than the curried parameters"));
                continue;
            };

            let mut deployment = create(curried, &mut self.generator.pool);

            // What the example asserts about its coin is what the coin is
            match self.spend(&deployment, &solution) {
                Ok((_, spend)) => deployment.coin = spend.facts,
                Err(reason) => self.report.examples_refused.push((index, reason)),
            }

            if let Some(same) = deployments.iter_mut().find(|other| {
                other.curried == deployment.curried
                    && other
                        .coin
                        .agrees_with(&deployment.coin, &deployment.puzzle_hash)
            }) {
                same.coin.add(deployment.coin);
                same.examples.push(solution);
            } else {
                deployment.examples.push(solution);
                deployments.push(deployment);
            }
        }

        if deployments.is_empty() {
            let count = self.target.curried();
            let made_up = if count == 0 { 1 } else { DEPLOYMENTS };
            for _ in 0..made_up {
                let curried: Vec<Value> = self.target.parameters[..count]
                    .iter()
                    .map(|parameter| self.generator.typed(parameter.shape, Side::Owner))
                    .collect();
                if !deployments
                    .iter()
                    .any(|deployment| deployment.curried == curried)
                {
                    deployments.push(create(curried, &mut self.generator.pool));
                }
            }
        }

        deployments
    }

    /// The next solution to run: an example, a new one that matches the parameter types, or one
    /// that was accepted before with a part of it changed.
    fn candidate(&mut self, deployment: &mut Deployment) -> Value {
        if let Some(example) = deployment.examples.pop() {
            return example;
        }

        if !deployment.corpus.is_empty() && !self.generator.rng.chance(3, 10) {
            let changed = self.changed(deployment);
            // Every change can nest a solution one deeper, and what walks a value only goes so
            // deep
            if changed.nesting() <= MAX_NESTING {
                return changed;
            }
        }

        let count = self.target.curried();
        let values = self.target.parameters[count..]
            .iter()
            .map(|parameter| self.generator.typed(parameter.shape, Side::Attacker))
            .collect();
        self.target.solution(values)
    }

    /// A solution that was accepted before, with a part of it changed.
    fn changed(&mut self, deployment: &Deployment) -> Value {
        let count = self.target.curried();
        let parameters = &self.target.parameters[count..];

        let index = self.generator.rng.below(deployment.corpus.len());
        let base = deployment.corpus[index].clone();

        if self.generator.rng.chance(1, 2) {
            // One parameter, or a part of it, made again to its type
            let (items, end) = base.items();
            let fixed = if self.target.spread {
                parameters.len() - 1
            } else {
                parameters.len()
            };
            if items.len() >= fixed && !parameters.is_empty() {
                let index = self.generator.rng.below(parameters.len());
                let mut values: Vec<Value> =
                    items[..fixed].iter().map(|&item| item.clone()).collect();
                if self.target.spread {
                    values.push(Value::list_with_end(
                        items[fixed..].iter().map(|&item| item.clone()),
                        end.clone(),
                    ));
                }
                values[index] = self
                    .generator
                    .retype(&values[index], parameters[index].shape);
                return self.target.solution(values);
            }
        }

        self.generator.malform(&base)
    }

    /// Runs the solution and judges its output, or says why it's refused.
    fn spend(
        &mut self,
        deployment: &Deployment,
        solution: &Value,
    ) -> Result<(Value, Spend), &'static str> {
        let arguments = Target::arguments(&deployment.curried, solution);
        let output =
            self.runner
                .run(self.program, &arguments)
                .map_err(|failure| match failure {
                    RunFailure::Failed
                    | RunFailure::WrongShape
                    | RunFailure::MissingValue
                    | RunFailure::ResourceLimit => "the puzzle fails",
                    RunFailure::CostExceeded => "the run costs too much",
                    RunFailure::OutputTooLarge => "the output is too large",
                })?;
        let mut spend = judge(&output, &deployment.puzzle_hash, &arguments, &mut self.keys)?;
        if !deployment
            .coin
            .agrees_with(&spend.facts, &deployment.puzzle_hash)
        {
            return Err("another coin is asserted than the example's");
        }
        // The attacker signs with the keys that it made up, so those signatures are no
        // obstacle. What's left is what it can't sign.
        spend
            .signatures
            .retain(|signature| !self.attacker_keys.contains(&signature.public_key));
        Ok((output, spend))
    }

    fn try_solution(&mut self, deployment: &mut Deployment, solution: &Value) {
        let (output, spend) = match self.spend(deployment, solution) {
            Ok(accepted) => accepted,
            Err(reason) => {
                *self.report.refused.entry(reason).or_default() += 1;
                return;
            }
        };

        self.report.accepted += 1;

        let mut hasher = DefaultHasher::new();
        solution.hash(&mut hasher);
        if deployment.seen.insert(hasher.finish()) {
            if deployment.corpus.len() < CORPUS {
                if self.rooms.corpus.take(&[solution], 0) {
                    deployment.corpus.push(solution.clone());
                }
            } else {
                let index = self.generator.rng.below(CORPUS);
                if self
                    .rooms
                    .corpus
                    .replace(&deployment.corpus[index], solution)
                {
                    deployment.corpus[index] = solution.clone();
                }
            }
            // What the puzzle computes is worth saying back to it: a hash that it outputs may
            // be one that another part of the solution has to equal
            for atom in output.atoms() {
                if atom.len() == 32
                    && self.generator.pool.hashes.len() < 64
                    && !self.generator.pool.hashes.iter().any(|hash| hash == atom)
                {
                    self.generator.pool.hashes.push(atom.to_vec());
                }
            }
        }

        // Two spends are of the same coin only if what they assert about it agrees, so a spend
        // of each kind is kept for everything that's asserted, for `unsigned` to find a pair
        // that does
        let (kept, most, room) = if spend.signatures.is_empty() {
            (&mut deployment.unsigned, UNSIGNED, &mut self.rooms.unsigned)
        } else {
            // Whether or not there's room to keep it
            deployment.needs_signature = true;
            (&mut deployment.signed, SIGNED, &mut self.rooms.signed)
        };
        if kept.len() < most
            && !kept.iter().any(|kept| kept.facts == spend.facts)
            && room.take(&[solution, &output], 0)
        {
            kept.push(Of {
                facts: spend.facts.clone(),
                solution: solution.clone(),
                output: output.clone(),
            });
        }

        self.check_overspend(deployment, solution, &output, &spend);
        self.check_malleable(deployment, solution, &output, &spend);
        self.check_properties(deployment, solution, &output);
    }

    fn wants(&self, builtin: Builtin) -> bool {
        self.config.builtins.contains(&builtin) && !self.findings.contains_key(builtin.name())
    }

    fn check_overspend(
        &mut self,
        deployment: &Deployment,
        solution: &Value,
        output: &Value,
        spend: &Spend,
    ) {
        if !self.wants(Builtin::Overspend) || !overspends(spend) {
            return;
        }
        let solution = self.shrink(solution, |search, solution| {
            search
                .spend(deployment, solution)
                .is_ok_and(|(_, spend)| overspends(&spend))
        });
        let (output, spend) = self
            .spend(deployment, &solution)
            .unwrap_or_else(|_| (output.clone(), spend.clone()));
        self.findings.insert(
            Builtin::Overspend.name().to_string(),
            Finding {
                message: format!(
                    "the spend asserts that the coin holds {} and creates coins that hold {}, and it needs no signature that an attacker can't make",
                    spend.facts.amount.unwrap_or_default(),
                    spend.created
                ),
                witnesses: vec![Witness {
                    curried: deployment.curried.clone(),
                    solution,
                    output,
                }],
            },
        );
    }

    fn check_malleable(
        &mut self,
        deployment: &mut Deployment,
        solution: &Value,
        output: &Value,
        spend: &Spend,
    ) {
        if !self.wants(Builtin::Malleable) {
            return;
        }

        let group = deployment
            .groups
            .get(&spend.signatures)
            .map_or(&[][..], Vec::as_slice);

        let other = group
            .iter()
            .find(|kept| {
                kept.facts
                    .agrees_with(&spend.facts, &deployment.puzzle_hash)
                    && kept.effects != spend.effects
            })
            .map(|kept| (kept.solution.clone(), kept.output.clone()));

        if let Some((other_solution, other_output)) = other {
            let signatures = spend.signatures.len();
            self.findings.insert(
                Builtin::Malleable.name().to_string(),
                Finding {
                    message: format!(
                        "two solutions are accepted for the same coin and need the same signatures ({}), and their conditions differ",
                        match signatures {
                            0 => "none that an attacker can't make".to_string(),
                            1 => "one".to_string(),
                            count => count.to_string(),
                        }
                    ),
                    witnesses: vec![
                        Witness {
                            curried: deployment.curried.clone(),
                            solution: other_solution,
                            output: other_output,
                        },
                        Witness {
                            curried: deployment.curried.clone(),
                            solution: solution.clone(),
                            output: output.clone(),
                        },
                    ],
                },
            );
            return;
        }

        if group.len() == GROUP
            || group
                .iter()
                .any(|kept| kept.facts == spend.facts && kept.effects == spend.effects)
        {
            return;
        }
        // The first spend of a group is kept with the signatures that the group is found by
        let signatures = if group.is_empty() {
            spend
                .signatures
                .iter()
                .map(|signature| KEPT + signature.public_key.len() + signature.message.len())
                .sum()
        } else {
            0
        };
        let values: Vec<&Value> = [solution, output]
            .into_iter()
            .chain(&spend.effects)
            .collect();
        if self.rooms.groups.take(&values, signatures) {
            deployment
                .groups
                .entry(spend.signatures.clone())
                .or_default()
                .push(Kept {
                    facts: spend.facts.clone(),
                    effects: spend.effects.clone(),
                    solution: solution.clone(),
                    output: output.clone(),
                });
        }
    }

    fn check_properties(&mut self, deployment: &Deployment, solution: &Value, output: &Value) {
        for index in 0..self.properties.len() {
            let (name, program) = self.properties[index].clone();
            if self.findings.contains_key(&name) {
                continue;
            }
            let holds = self.holds(program, deployment, solution, output);
            if holds.is_some() {
                *self.report.property_checks.entry(name.clone()).or_default() += 1;
            }
            match holds {
                Some(true) => {}
                Some(false) => {
                    let solution = self.shrink(solution, |search, solution| {
                        search.spend(deployment, solution).is_ok_and(|(output, _)| {
                            search.holds(program, deployment, solution, &output) == Some(false)
                        })
                    });
                    let output = self
                        .spend(deployment, &solution)
                        .map_or_else(|_| output.clone(), |(output, _)| output);
                    self.findings.insert(
                        name.clone(),
                        Finding {
                            message: format!("`{name}` is false for a spend that's accepted"),
                            witnesses: vec![Witness {
                                curried: deployment.curried.clone(),
                                solution,
                                output,
                            }],
                        },
                    );
                }
                None => *self.report.property_errors.entry(name).or_default() += 1,
            }
        }
    }

    /// Whether a property of the property file holds for a spend, or `None` if it fails to run.
    fn holds(
        &mut self,
        program: NodePtr,
        deployment: &Deployment,
        solution: &Value,
        output: &Value,
    ) -> Option<bool> {
        let arguments = Value::list([
            output.clone(),
            solution.clone(),
            Value::list(deployment.curried.iter().cloned()),
        ]);
        let result = self.runner.run(program, &arguments).ok()?;
        Some(!result.is_nil())
    }

    /// A spend that needs no signature breaks `unsigned` once another spend of the same coin is
    /// known to need one: a puzzle that never asks for a signature has none to go without, and
    /// neither has a coin that the puzzle never asks one for.
    fn finish_unsigned(&mut self, deployment: &mut Deployment) {
        if !self.wants(Builtin::Unsigned) {
            return;
        }
        let Some(index) = deployment
            .unsigned
            .iter()
            .position(|unsigned| deployment.signed_for(&unsigned.facts).is_some())
        else {
            return;
        };
        let found = deployment.unsigned.swap_remove(index);
        let deployment = &*deployment;
        let solution = self.shrink(&found.solution, |search, solution| {
            search.spend(deployment, solution).is_ok_and(|(_, spend)| {
                spend.signatures.is_empty() && deployment.signed_for(&spend.facts).is_some()
            })
        });
        let (output, facts) = self
            .spend(deployment, &solution)
            .map_or((found.output, found.facts), |(output, spend)| {
                (output, spend.facts)
            });
        // The spend that needs a signature is shown with it: what the two assert is what says
        // that one coin can be spent both ways
        let Some(signed) = deployment.signed_for(&facts) else {
            return;
        };
        self.findings.insert(
            Builtin::Unsigned.name().to_string(),
            Finding {
                message: "the first solution is accepted with no signature that an attacker can't make, while the second needs one, and both can be spends of the same coin".to_string(),
                witnesses: vec![
                    Witness {
                        curried: deployment.curried.clone(),
                        solution,
                        output,
                    },
                    Witness {
                        curried: deployment.curried.clone(),
                        solution: signed.solution.clone(),
                        output: signed.output.clone(),
                    },
                ],
            },
        );
    }

    /// The smallest solution that's found to still break a property, by replacing parts of it
    /// with nil or with a part of themselves for as long as `breaks` stays true, and for as
    /// long as the runs together cost less than the limit.
    fn shrink(&mut self, solution: &Value, breaks: impl Fn(&mut Self, &Value) -> bool) -> Value {
        let mut best = solution.clone();
        let mut runs = 0;

        loop {
            let mut smaller = None;
            let size = best.size();

            'positions: for position in 0..size {
                for candidate in simpler(&best, position) {
                    if runs == SHRINK_RUNS || self.runner.spent() >= self.config.max_total_cost {
                        break 'positions;
                    }
                    runs += 1;
                    self.report.runs += 1;
                    if candidate.size() < size && breaks(self, &candidate) {
                        smaller = Some(candidate);
                        break 'positions;
                    }
                }
            }

            match smaller {
                Some(candidate) => best = candidate,
                None => return best,
            }
        }
    }

    fn verdicts(&mut self, deployments: &[Deployment]) {
        let signed = deployments
            .iter()
            .any(|deployment| deployment.needs_signature);

        for &builtin in &self.config.builtins {
            let verdict = if let Some(finding) = self.findings.remove(builtin.name()) {
                Verdict::Broken(finding)
            } else if self.report.accepted == 0 {
                Verdict::NotChecked("no solution was accepted")
            } else if builtin == Builtin::Unsigned && !signed {
                Verdict::NotApplicable(
                    "no accepted spend needs a signature that an attacker can't make",
                )
            } else {
                Verdict::Held
            };
            self.report
                .verdicts
                .push((builtin.name().to_string(), verdict));
        }

        for (name, _) in self.properties.clone() {
            let verdict = if let Some(finding) = self.findings.remove(&name) {
                Verdict::Broken(finding)
            } else if self.report.accepted == 0 {
                Verdict::NotChecked("no solution was accepted")
            } else if !self.report.property_checks.contains_key(&name) {
                Verdict::NotChecked("it failed to run on every accepted spend")
            } else {
                Verdict::Held
            };
            self.report.verdicts.push((name, verdict));
        }
    }
}

/// Whether the spend creates more than it asserts that the coin holds, with no signature needed
/// that an attacker can't make.
fn overspends(spend: &Spend) -> bool {
    spend.signatures.is_empty()
        && spend
            .facts
            .amount
            .is_some_and(|amount| spend.created > u128::from(amount))
}

/// The value with the part at the position (counting the value itself, then its first part and
/// everything in it, then its rest) replaced by something simpler: nil, or one of its own parts.
fn simpler(value: &Value, position: usize) -> Vec<Value> {
    let Some(part) = value.part(position) else {
        return Vec::new();
    };

    let mut replacements = Vec::new();
    if let Value::Pair(first, rest) = part {
        replacements.push(rest.as_ref().clone());
        replacements.push(first.as_ref().clone());
    }
    if !part.is_nil() {
        replacements.push(Value::nil());
    }

    replacements
        .into_iter()
        .map(|with| value.with_part(position, with))
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{AtomShape, Shape};

    /// A target of a curried integer, an integer and a hash, with the hash spread or not.
    fn target(spread: bool) -> Target {
        let mut shapes = Shapes::default();
        let int = shapes.add(Shape::Atom(AtomShape::Int));
        let hash = shapes.add(Shape::Atom(AtomShape::Bytes(Some(32))));
        let parameter = |name: &str, curried, shape| Parameter {
            name: name.to_string(),
            curried,
            shape,
        };
        Target {
            program: Vec::new(),
            flags: ClvmFlags::empty(),
            parameters: vec![
                parameter("limit", true, int),
                parameter("amount", false, int),
                parameter("hash", false, hash),
            ],
            spread,
            shapes,
        }
    }

    #[test]
    fn a_solution_is_typed_if_each_value_is_and_nothing_follows() {
        let hash = Value::atom([5; 32]);
        for spread in [false, true] {
            let target = target(spread);
            let solution = target.solution(vec![Value::int(7), hash.clone()]);
            assert!(target.is_typed(&solution));

            // Another integer is still one, and a pair isn't
            assert!(target.is_typed(&solution.with_part(1, Value::int(-1))));
            assert!(!target.is_typed(&solution.with_part(1, Value::list([Value::int(7)]))));
            // A hash that's a byte short, and a solution that's a value short
            let short = target.solution(vec![Value::int(7), Value::atom([5; 31])]);
            assert!(!target.is_typed(&short));
            assert!(!target.is_typed(&Value::list([Value::int(7)])));
            assert!(!target.is_typed(&Value::nil()));
        }

        // Where the last parameter isn't spread, the solution ends in nil after it
        let ended = Value::list([Value::int(7), hash.clone()]);
        let extra = Value::list([Value::int(7), hash.clone(), Value::int(1)]);
        let spread = Value::pair(Value::int(7), hash);
        assert!(target(false).is_typed(&ended));
        assert!(!target(false).is_typed(&extra));
        assert!(!target(false).is_typed(&spread));
        assert!(target(true).is_typed(&spread));
        assert!(!target(true).is_typed(&ended));
    }

    #[test]
    fn what_is_kept_takes_room_until_there_is_none() {
        // 3 nodes and no bytes, and 1 node of 1,000 bytes
        let small = Value::list([Value::nil()]);
        let large = Value::atom([7; 1000]);
        assert_eq!(small.weight(), 192);
        assert_eq!(large.weight(), 1064);

        let mut room = Room::new(2000);
        assert!(room.take(&[&small], 0));
        assert_eq!(room.left, 2000 - 192 - KEPT);
        // What doesn't fit isn't kept, and leaves the room to what does
        assert!(!room.full);
        assert!(!room.take(&[&small, &large], 100));
        assert!(room.full);
        assert!(room.take(&[&large], 0));
        assert_eq!(room.left, 2000 - 192 - 1064 - 2 * KEPT);
        assert!(!room.take(&[&small], 0));

        // A value that replaces another gets the room that the other had
        assert!(room.replace(&large, &small));
        assert_eq!(room.left, 2000 - 2 * 192 - 2 * KEPT);
        assert!(!room.replace(&small, &Value::atom([7; 3000])));
        assert!(room.replace(&small, &large));
    }

    #[test]
    fn simpler_values_drop_an_item_or_empty_a_part() {
        let value = Value::list([Value::int(1), Value::int(2)]);
        // The whole value: its rest, its first item, nil
        assert_eq!(
            simpler(&value, 0),
            [Value::list([Value::int(2)]), Value::int(1), Value::nil()]
        );
        // The first item
        assert_eq!(
            simpler(&value, 1),
            [Value::list([Value::nil(), Value::int(2)])]
        );
        // Past the end
        assert!(simpler(&value, 9).is_empty());
    }
}
