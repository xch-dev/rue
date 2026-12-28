//! Finds the functions whose value is inspected where it isn't the program they're built as.
//!
//! A function that's used as a value is the program it's compiled to on its own (see
//! [`crate::program_value`]), except for two kinds of references, since a program can't contain
//! itself:
//!
//! - In a function's own program, the function is the entrypoint, so it refers to itself through
//!   the environment.
//! - Functions that use each other as values are lowered as closures, wherever they're used.
//!
//! Calling one of those values does the same thing as calling the function, so passing a function
//! to another one that calls it is fine, as is returning it or putting it in a list. But its tree
//! hash isn't the hash of the program that's built, so this follows where those values can go, and
//! reports the ones that reach something that depends on how they're represented: an operator such
//! as `sha256tree`, or a type guard that checks them, which is how the standard library's
//! `tree_hash` goes through a value.
//!
//! An external function that's loaded from a file can inspect its arguments too, and so can one
//! that the program is given in its solution, so passing one of the values to either is reported as
//! well, unless the parameter's type says that it's a function, which it's expected to only call.
//! That can call the functions it's given, with functions of its own, so they're evaluated too.
//!
//! The code is evaluated with the functions that each value can have in it, rather than the values
//! themselves (see [`Contents`]). Each call of a function is evaluated with what that call is
//! given, so what one of them does with a function doesn't matter to the others, and calls that are
//! given the same are only evaluated once (see [`Call`]). The same code can also be in more than
//! one program, where a function's value is something else, so what's in a function's own program
//! is evaluated separately (see [`Program`]).
//!
//! That would never end for a function that calls itself with more each time, so there are limits
//! to how much is told apart: how many calls of a function are, and how many places in a value the
//! same function can be, and how deep. Past them, more functions are found in a value than can
//! really be in it, rather than fewer. If it still takes too long, no calls are told apart at all.

use std::{
    cmp::Reverse,
    collections::{BTreeMap, BTreeSet, HashMap, HashSet, btree_map::Entry},
    iter, mem,
    rc::Rc,
};

use indexmap::IndexSet;
use rue_types::{
    BuiltinTypes, Check, FunctionPosition, PathStep, StructChecks, TypeId, TypePath, can_be_opaque,
    checks_opaque_value, contains_opaque_value, extract_structs, function_types, is_function_at,
    may_contain_function, rules_out_function, substitute, types_at_path,
};

use crate::{
    Database, Declaration, FieldAccess, FieldKind, FunctionCall, FunctionKind, FunctionSymbol, Hir,
    HirId, ParameterSymbol, Statement, Symbol, SymbolId, UnaryOp,
    program_value::{find_value_references, is_candidate},
};

/// A reference to a function as a value that isn't the program the function is built as, which
/// reaches something that depends on how the value is represented.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ExposedProgram {
    pub function: SymbolId,
    pub reference: HirId,
    pub kind: ExposedProgramKind,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ExposedProgramKind {
    /// The reference is a part of the function's own program.
    Recursive,
    /// The function doesn't have a program that can be used as a value, since it and the other
    /// function use each other as values.
    Cyclic(SymbolId),
}

/// Finds the exposed references in the roots, which are functions and constants, and everything
/// they refer to, in the order that they're found. The entrypoints are the functions that can be
/// run on their own, whose arguments could be anything. The program constants must have been added
/// first (see [`Database::add_program_constants`]).
pub fn find_exposed_programs(
    db: &mut Database,
    builtins: &BuiltinTypes,
    roots: &[SymbolId],
    entrypoints: &HashSet<SymbolId>,
) -> Vec<ExposedProgram> {
    // Every function is its own program everywhere unless one of them uses itself as a value,
    // which is rare. That includes the ones that use each other.
    if !db.has_self_references()
        || !find_value_references(db, roots.iter().copied())
            .into_iter()
            .chain(roots.iter().copied())
            .any(|function| db.uses_itself(function))
    {
        return Vec::new();
    }

    evaluate_roots(db, builtins, roots, entrypoints, true)
        .or_else(|| evaluate_roots(db, builtins, roots, entrypoints, false))
        .expect("there's only a limit if calls are told apart")
}

/// Finds the exposed references by evaluating the roots, unless telling the calls of each function
/// apart takes too long.
fn evaluate_roots(
    db: &mut Database,
    builtins: &BuiltinTypes,
    roots: &[SymbolId],
    entrypoints: &HashSet<SymbolId>,
    tells_calls_apart: bool,
) -> Option<Vec<ExposedProgram>> {
    let mut evaluator = Evaluator::new(db, builtins, tells_calls_apart);

    for &root in roots {
        evaluator.evaluate_root(root, entrypoints.contains(&root));
    }

    // Each call that's waiting is evaluated once before the ones that are added in the meantime, so
    // that they've got more of what's changed by then
    while !evaluator.queue.is_empty() && !evaluator.has_given_up() {
        for call in mem::take(&mut evaluator.queue) {
            evaluator.run(call);
        }
    }

    (!evaluator.has_given_up()).then(|| evaluator.exposed_programs())
}

/// The program that code is in: the function's own if there is one, for a function that uses itself
/// as a value, and otherwise any other program.
type Program = Option<SymbolId>;

/// How many places in a value the same function can be before the items of a list aren't told apart
/// anymore, and then what's in different parts of the value.
const MAX_POSITIONS: usize = 16;

/// How many places are left once they aren't told apart, if that's possible, so that it isn't done
/// again for each one that's added after that.
const MERGED_POSITIONS: usize = 8;

/// How deep in a value a function can be before the items of the list that it's furthest along
/// aren't told apart anymore, and then what's in different parts of the value.
const MAX_DEPTH: usize = 32;

/// How many calls of the same function in a program are told apart. The rest are evaluated
/// together.
const MAX_CALLS: usize = 256;

/// How many calls of a function that makes lambdas are told apart, which is fewer since the lambdas
/// that each of them makes are different values.
const MAX_CALLS_WITH_LAMBDAS: usize = 16;

/// How much work is done to tell calls apart, which takes about a second, or a few at most. Past
/// that, every call of a function in the same program is evaluated together instead, and so is each
/// place that the same function is in what it's given or returns.
const MAX_STEPS: usize = 40_000_000;

/// How much work it is to look up a call, compared to a node.
const STEPS_PER_CALL: usize = 32;

/// Like [`MAX_DEPTH`], for what calls that aren't told apart are given and return.
const MAX_SIMPLE_DEPTH: usize = 8;

/// A function that's a value, along with the reference to it that is.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
struct FunctionValue {
    function: SymbolId,
    reference: HirId,
    program: Program,
    /// The call that a lambda was made in, whose values it captures.
    parent: Option<CallId>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
enum Source {
    Function(FunctionValue),
    /// Something from outside of the program, such as the solution, which can have any functions in
    /// it that its types allow (see [`Evaluator::unknown_types`]).
    Unknown(usize),
}

/// Where something is in a value.
#[derive(Debug, Default, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
struct Position {
    /// There's always a first part after any number of rests.
    path: Vec<PathStep>,
    /// Whether it could be anywhere in what's at the path, rather than being all of it.
    within: bool,
    /// The semantic types of the structs and enum variants that it's in, and how much of the path
    /// leads to each of them, in that order.
    structs: Vec<(usize, TypeId)>,
}

/// How many times the rest is taken before each first part on a path, and after the last of them,
/// and whether it can be more than that.
type Rests = Vec<(usize, bool)>;

/// A position by the lists that it's in, to compare it with others.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
struct Shape {
    rests: Rests,
    within: bool,
    /// How many first parts are before each struct, and how many steps after that.
    structs: Vec<(usize, usize, TypeId)>,
}

/// The rests with an index in a [`Shape`], which positions can be merged at.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct Level {
    kind: LevelKind,
    index: usize,
}

/// What rests lead to, from what loses the least by not telling it apart to what loses the most.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum LevelKind {
    Items,
    /// The fields of a struct.
    Fields,
    /// The end of the path, which could be anywhere in the tail of a list after that.
    Tail,
}

/// The functions that can be in a value, and where they are. The same contents are shared by the
/// values that have them.
#[derive(Debug, Default, Clone, PartialEq, Eq, Hash)]
struct Contents(Rc<BTreeMap<Source, BTreeSet<Position>>>);

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
struct CallId(usize);

/// What a call evaluates.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
enum Code {
    /// The body of a function, or the value of a constant.
    Symbol(SymbolId),
    /// A const expression, which is evaluated as a program of its own.
    Const(HirId),
    /// What functions that aren't known can do with something they're given as the type, which has
    /// been substituted: inspect it, and call the functions in it.
    Outside(TypeId),
}

/// What tells the calls of a function apart.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
struct CallKey {
    program: Program,
    code: Code,
    /// The calls that a lambda or loop could have been made in, whose values it captures. There's
    /// only one unless this stands for more than one call.
    parents: Vec<CallId>,
    /// What's given for each of the parameters.
    arguments: Vec<Contents>,
}

/// An evaluation of a function with the arguments it's given, or of the calls to it that aren't
/// told apart, with everything that any of them are given.
#[derive(Debug)]
struct Call {
    key: CallKey,
    /// The values of the bindings that have been evaluated.
    bindings: HashMap<SymbolId, Contents>,
    returned: Contents,
    is_running: bool,
    /// The bindings that have been evaluated since it was last started.
    visited: HashSet<SymbolId>,
}

/// Something about a call that others are evaluated with, so they're evaluated again if there's
/// more in it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
enum Dependency {
    Return(CallId),
    Local(CallId, SymbolId),
    /// The calls that it was made in.
    Parents(CallId),
}

/// Something that depends on how a value is represented.
#[derive(Debug, Clone, Copy)]
enum Inspection<'a> {
    /// Depends on all of the value.
    All,
    /// A type guard, with the type of the value and what's checked.
    Guard(Option<TypeId>, &'a Check),
    /// Passed as a parameter of the type to a function that isn't known, which can inspect anything
    /// that the type doesn't say is a function.
    Parameter(TypeId),
}

/// What a guard shows about the value of a node.
#[derive(Debug)]
struct Narrowing {
    /// The substituted types that the value can have without the guard, and with it.
    declared: Vec<TypeId>,
    narrowed: Vec<TypeId>,
    /// Whether a function can't be at each of the positions that have been looked at.
    is_ruled_out: HashMap<Position, bool>,
}

struct Evaluator<'a> {
    db: &'a mut Database,
    builtins: &'a BuiltinTypes,
    /// Whether the calls of a function are told apart by what they're given.
    tells_calls_apart: bool,
    /// How many nodes have been evaluated, and how much was in their values.
    steps: usize,
    substituted: HashMap<TypeId, TypeId>,
    structs: HashMap<TypeId, Option<TypeId>>,
    may_contain_function: HashMap<TypeId, bool>,
    /// The nodes that are narrowed, with the type that each of them is narrowed to.
    narrowing_ids: HashMap<(HirId, TypeId), Option<usize>>,
    narrowings: Vec<Narrowing>,
    struct_checks: StructChecks,
    /// The types that each source from outside of the program can have. They've been substituted.
    unknown_types: IndexSet<Vec<TypeId>>,
    calls: Vec<Call>,
    call_ids: HashMap<CallKey, CallId>,
    /// How many calls of the code are told apart, and the one that the rest are evaluated as.
    call_counts: HashMap<(Program, Code), usize>,
    merged_calls: HashMap<(Program, Code), CallId>,
    /// The code that's been found to make lambdas, which is known once it's been evaluated.
    makes_lambdas: HashSet<(Program, Code)>,
    dependents: HashMap<Dependency, IndexSet<CallId>>,
    /// The calls that something they were evaluated with has changed for.
    queue: IndexSet<CallId>,
    /// Every reference to a function as a value, in the order they were found.
    references: IndexSet<HirId>,
    exposed: HashMap<HirId, FunctionValue>,
    /// The functions whose programs are inspected, which can be called from outside.
    built_programs: HashSet<SymbolId>,
}

impl<'a> Evaluator<'a> {
    fn new(db: &'a mut Database, builtins: &'a BuiltinTypes, tells_calls_apart: bool) -> Self {
        Self {
            db,
            builtins,
            tells_calls_apart,
            steps: 0,
            substituted: HashMap::new(),
            structs: HashMap::new(),
            may_contain_function: HashMap::new(),
            narrowing_ids: HashMap::new(),
            narrowings: Vec::new(),
            struct_checks: StructChecks::default(),
            unknown_types: IndexSet::new(),
            calls: Vec::new(),
            call_ids: HashMap::new(),
            call_counts: HashMap::new(),
            merged_calls: HashMap::new(),
            makes_lambdas: HashSet::new(),
            dependents: HashMap::new(),
            queue: IndexSet::new(),
            references: IndexSet::new(),
            exposed: HashMap::new(),
            built_programs: HashSet::new(),
        }
    }

    fn evaluate_root(&mut self, symbol: SymbolId, is_entrypoint: bool) {
        let arguments = if is_entrypoint {
            self.unknown_arguments(symbol)
        } else {
            self.no_arguments(symbol)
        };

        let mut programs = vec![None];

        // What a function without a program that's a value does in its own program is the same as
        // what it does in others, and only which error it is depends on it
        if self.db.uses_itself(symbol)
            && (self.tells_calls_apart || self.db.program_constant(symbol).is_some())
        {
            programs.push(Some(symbol));
        }

        for program in programs {
            self.call(CallKey {
                program,
                code: Code::Symbol(symbol),
                parents: Vec::new(),
                arguments: arguments.clone(),
            });
        }
    }

    /// Whether telling the calls apart took too long, so what's been found isn't everything.
    fn has_given_up(&self) -> bool {
        self.tells_calls_apart && self.steps > MAX_STEPS
    }

    fn no_arguments(&self, symbol: SymbolId) -> Vec<Contents> {
        match self.db.symbol(symbol) {
            Symbol::Function(function) => vec![Contents::default(); function.parameters.len()],
            _ => Vec::new(),
        }
    }

    fn parameter_type(&self, function: SymbolId, index: usize) -> Option<TypeId> {
        let Symbol::Function(function) = self.db.symbol(function) else {
            return None;
        };

        match self.db.symbol(*function.parameters.get(index)?) {
            Symbol::Parameter(ParameterSymbol { ty, .. }) => Some(*ty),
            _ => None,
        }
    }

    /// The arguments of a call from outside of the program.
    fn unknown_arguments(&mut self, symbol: SymbolId) -> Vec<Contents> {
        let mut arguments = self.no_arguments(symbol);

        for (index, argument) in arguments.iter_mut().enumerate() {
            if let Some(ty) = self.parameter_type(symbol, index) {
                *argument = self.unknown(ty);
            }
        }

        arguments
    }

    /// Something of the type that's from outside of the program, which could have any functions in
    /// it that the type allows.
    fn unknown(&mut self, ty: TypeId) -> Contents {
        let ty = self.substituted(ty);
        self.unknown_of(vec![ty])
    }

    /// The same type without any generics to replace, which is only made once, so that the types it
    /// leads to are the same each time.
    fn substituted(&mut self, ty: TypeId) -> TypeId {
        *self
            .substituted
            .entry(ty)
            .or_insert_with(|| substitute(self.db.types_mut(), ty))
    }

    /// The semantic type of the struct or enum variant that the type is.
    fn struct_of(&mut self, ty: TypeId) -> Option<TypeId> {
        *self.structs.entry(ty).or_insert_with(|| {
            let structs = extract_structs(self.db.types_mut(), ty)?;
            Some(structs.first()?.semantic)
        })
    }

    /// Like [`Self::unknown`], for types that have been substituted.
    fn unknown_of(&mut self, types: Vec<TypeId>) -> Contents {
        if types.iter().any(|&ty| self.may_contain_function(ty)) {
            let (id, _) = self.unknown_types.insert_full(types);
            Contents::new(Source::Unknown(id), Position::default())
        } else {
            Contents::default()
        }
    }

    fn may_contain_function(&mut self, ty: TypeId) -> bool {
        *self
            .may_contain_function
            .entry(ty)
            .or_insert_with(|| may_contain_function(self.db.types_mut(), self.builtins, ty))
    }

    /// The call with the key, or the merged one that it's a part of. It's been evaluated, unless
    /// it's running already or every call is merged. What it returns can change until the queue is
    /// empty.
    fn call(&mut self, key: CallKey) -> CallId {
        self.steps += STEPS_PER_CALL;

        if let Some(&id) = self.call_ids.get(&key) {
            return id;
        }

        let code = (key.program, key.code);
        let count = self.call_counts.entry(code).or_default();

        let max_calls = if self.makes_lambdas.contains(&code) {
            MAX_CALLS_WITH_LAMBDAS
        } else {
            MAX_CALLS
        };

        if !self.tells_calls_apart || *count >= max_calls {
            return self.merged_call(key);
        }

        *count += 1;
        let id = self.add_call(key.clone());
        self.call_ids.insert(key, id);
        self.run(id);
        id
    }

    /// The call that stands for every call of the code that isn't told apart, with this one's
    /// arguments added to it.
    fn merged_call(&mut self, key: CallKey) -> CallId {
        let code = (key.program, key.code);

        let Some(&id) = self.merged_calls.get(&code) else {
            let id = self.add_call(key);
            self.merged_calls.insert(code, id);
            self.run_merged(id);
            return id;
        };

        let merged = &mut self.calls[id.0].key;
        let mut has_new_parent = false;

        for parent in key.parents {
            if !merged.parents.contains(&parent) {
                merged.parents.push(parent);
                has_new_parent = true;
            }
        }

        let mut has_changed = has_new_parent;

        for (merged, argument) in merged.arguments.iter_mut().zip(&key.arguments) {
            if merged.extend(argument) {
                has_changed = true;

                if !self.tells_calls_apart {
                    merged.simplify();
                }
            }
        }

        if has_new_parent {
            self.notify(Dependency::Parents(id));
        }

        if has_changed {
            if let Some(function) = self.function_of(id) {
                for parameter in function.parameters.clone() {
                    self.notify(Dependency::Local(id, parameter));
                }
            }

            self.run_merged(id);
        }

        id
    }

    /// Evaluates a merged call. If every call is merged, that's left for later, since there are
    /// usually more arguments to come.
    fn run_merged(&mut self, id: CallId) {
        if self.tells_calls_apart {
            self.run(id);
        } else {
            self.queue.insert(id);
        }
    }

    fn add_call(&mut self, key: CallKey) -> CallId {
        let id = CallId(self.calls.len());
        self.calls.push(Call {
            key,
            bindings: HashMap::new(),
            returned: Contents::default(),
            is_running: false,
            visited: HashSet::new(),
        });
        id
    }

    /// Evaluates the call, and again if it depends on itself.
    fn run(&mut self, id: CallId) {
        if self.calls[id.0].is_running {
            self.queue.insert(id);
            return;
        }

        loop {
            self.queue.swap_remove(&id);

            let call = &mut self.calls[id.0];
            call.is_running = true;
            call.visited.clear();

            let returned = rue_types::grow_stack(|| self.evaluate(id));
            self.add_returned(id, &returned);
            self.calls[id.0].is_running = false;

            if !self.queue.contains(&id) || self.has_given_up() {
                break;
            }
        }
    }

    fn evaluate(&mut self, id: CallId) -> Contents {
        let symbol = match self.calls[id.0].key.code {
            Code::Const(value) => return self.visit(id, value),
            Code::Outside(ty) => {
                self.evaluate_outside(id, ty);
                return Contents::default();
            }
            Code::Symbol(symbol) => symbol,
        };

        match self.db.symbol(symbol) {
            Symbol::Function(function) if function.kind == FunctionKind::External => {
                let return_type = function.return_type;

                for (index, argument) in self.calls[id.0]
                    .key
                    .arguments
                    .clone()
                    .into_iter()
                    .enumerate()
                {
                    if let Some(ty) = self.parameter_type(symbol, index) {
                        let ty = self.substituted(ty);
                        self.pass_outside(id, argument, ty);
                    }
                }

                self.unknown(return_type)
            }
            Symbol::Function(function) => self.visit(id, function.body),
            Symbol::Constant(constant) => self.visit(id, constant.value.hir),
            _ => Contents::default(),
        }
    }

    /// Evaluates the calls that something has changed for again.
    fn notify(&mut self, dependency: Dependency) {
        if let Some(dependents) = self.dependents.get(&dependency) {
            self.queue.extend(dependents);
        }
    }

    fn add_returned(&mut self, id: CallId, contents: &Contents) {
        let returned = &mut self.calls[id.0].returned;

        if returned.extend(contents) {
            if !self.tells_calls_apart {
                returned.simplify();
            }

            self.notify(Dependency::Return(id));
        }
    }

    /// The function that the call evaluates, unless it's a constant or const expression.
    fn function_of(&self, id: CallId) -> Option<&FunctionSymbol> {
        let Code::Symbol(symbol) = self.calls[id.0].key.code else {
            return None;
        };

        match self.db.symbol(symbol) {
            Symbol::Function(function) => Some(function),
            _ => None,
        }
    }

    /// What the call with the key returns, as far as it's known.
    fn returned_from(&mut self, caller: CallId, key: CallKey) -> Contents {
        self.steps += key.arguments.iter().map(Contents::size).sum::<usize>();
        let id = self.call(key);
        self.depend(caller, Dependency::Return(id));
        let returned = self.calls[id.0].returned.clone();
        self.steps += returned.size();
        returned
    }

    fn depend(&mut self, call: CallId, dependency: Dependency) {
        self.dependents.entry(dependency).or_default().insert(call);
    }

    /// The value of a parameter or binding, if it's been evaluated in the call or one that it was
    /// made in.
    fn local(&mut self, id: CallId, symbol: SymbolId) -> Option<Contents> {
        let mut value: Option<Contents> = None;
        let mut stack = vec![id];
        let mut visited = HashSet::new();

        while let Some(current) = stack.pop() {
            if !visited.insert(current) {
                continue;
            }

            let call = &self.calls[current.0];
            let found = call.bindings.get(&symbol).or_else(|| {
                let parameters = &self.function_of(current)?.parameters;
                let index = parameters.iter().position(|&p| p == symbol)?;
                Some(&call.key.arguments[index])
            });

            let Some(found) = found else {
                stack.extend(&call.key.parents);
                self.depend(id, Dependency::Parents(current));
                self.depend(id, Dependency::Local(current, symbol));
                continue;
            };

            value.get_or_insert_default().extend(found);

            if current != id {
                self.depend(id, Dependency::Local(current, symbol));
            }
        }

        value
    }

    fn visit_binding(&mut self, id: CallId, symbol: SymbolId) {
        if !self.calls[id.0].visited.insert(symbol) {
            return;
        }

        let Symbol::Binding(binding) = self.db.symbol(symbol) else {
            return;
        };
        let value = binding.value.clone();
        let contents = self.visit(id, value.hir);

        // The type of a value or field that's bound by a pattern is only recorded in its binding
        let mut contents = self.narrow(contents, value.hir, Some(value.ty));

        if is_part(self.db.hir(value.hir)) {
            self.apply_type(&mut contents, Some(value.ty));
        }

        let bound = self.calls[id.0].bindings.entry(symbol).or_default();

        if bound.extend(&contents) {
            self.notify(Dependency::Local(id, symbol));
        }
    }

    /// The functions that can be in what the node evaluates to.
    fn visit(&mut self, id: CallId, hir: HirId) -> Contents {
        if self.has_given_up() {
            return Contents::default();
        }

        let contents = rue_types::grow_stack(|| self.visit_inner(id, hir));
        self.steps += 1 + contents.size();
        contents
    }

    fn visit_inner(&mut self, id: CallId, hir: HirId) -> Contents {
        match self.db.hir(hir).clone() {
            Hir::Reference(symbol) => {
                let contents = self.visit_symbol(id, hir, symbol);
                self.narrow(contents, hir, self.db.hir_type(hir))
            }
            Hir::Lambda(function) => {
                let key = &self.calls[id.0].key;
                self.makes_lambdas.insert((key.program, key.code));
                self.function_value(id, function, hir, true)
            }
            Hir::Program(function) => self.function_value(id, function, hir, false),
            Hir::Cast(value) => self.visit(id, value),
            Hir::If(condition, then, else_, _) => {
                self.visit(id, condition);
                let mut contents = self.visit(id, then);
                contents.extend(&self.visit(id, else_));
                contents
            }
            // What's only in a debug build is a part of the function's own program there too
            Hir::Block(block) => {
                for statement in block.reachable_statements() {
                    if let Statement::Let(symbol, _) = statement {
                        self.visit_binding(id, *symbol);
                    }

                    for hir in statement.hirs() {
                        let contents = self.visit(id, hir);

                        if matches!(statement, Statement::Return(..)) {
                            self.add_returned(id, &contents);
                        }
                    }
                }

                block
                    .reachable_body()
                    .map(|body| self.visit(id, body))
                    .unwrap_or_default()
            }
            Hir::FunctionCall(call) => self.visit_call(id, &call),
            Hir::Const(expr) => self.returned_from(
                id,
                CallKey::without_arguments(None, Code::Const(expr.value)),
            ),
            Hir::Guard(guard) => {
                let contents = self.visit(id, guard.value);
                let check = guard.runtime_check();

                if let Some((ty, path)) = self.type_of(guard.value) {
                    let check = check_at(check, &path);
                    self.inspect(&contents.at(&path), Inspection::Guard(Some(ty), &check));
                } else {
                    self.inspect(&contents, Inspection::Guard(None, &check));
                }

                Contents::default()
            }
            Hir::FieldAccess(FieldAccess {
                value,
                kind: FieldKind::Path(path),
                ..
            }) => self.visit_part(id, hir, value, &path),
            Hir::Unary(UnaryOp::First, value) => {
                self.visit_part(id, hir, value, &[TypePath::First])
            }
            Hir::Unary(UnaryOp::Rest, value) => self.visit_part(id, hir, value, &[TypePath::Rest]),
            Hir::Pair(first, rest) => {
                let mut contents = Contents::default();
                self.visit_at(id, first, &[TypePath::First], &mut contents);
                self.visit_at(id, rest, &[TypePath::Rest], &mut contents);
                contents
            }
            Hir::List(list) => {
                let mut contents = Contents::default();

                for (index, &item) in list.items.iter().enumerate() {
                    let is_tail = !list.nil_terminated && index + 1 == list.items.len();
                    self.visit_at(id, item, &item_path(index, is_tail), &mut contents);
                }

                contents
            }
            Hir::Struct(initializer) => {
                let shape = initializer.shape();
                let semantic = self.struct_of(initializer.ty);
                let mut contents = Contents::default();

                for (index, value) in initializer.values().enumerate() {
                    let path = shape.path(index).expect("every value is in the shape");
                    let mut field = self.visit(id, value).at(&path);

                    // It has to be known that they're fields before they're merged
                    if let Some(semantic) = semantic {
                        field = field.in_struct(semantic);
                    }

                    contents.extend(&field);
                }

                contents
            }
            // Everything else depends on its operands, and evaluates to an atom, or to something
            // that's made of them
            node => {
                for child in node.children() {
                    let contents = self.visit(id, child);
                    self.inspect(&contents, Inspection::All);
                }

                Contents::default()
            }
        }
    }

    fn visit_symbol(&mut self, id: CallId, hir: HirId, symbol: SymbolId) -> Contents {
        match self.db.symbol(symbol) {
            Symbol::Function(_) => self.function_value(id, symbol, hir, false),
            // A constant that's declared can't depend on the program it's in, since it would
            // depend on itself, which is reported where it's declared. The default value of a
            // field is a constant without a name, which can.
            Symbol::Constant(constant) => {
                let program = self.program_of(id).filter(|_| constant.name.is_none());
                self.returned_from(
                    id,
                    CallKey::without_arguments(program, Code::Symbol(symbol)),
                )
            }
            Symbol::Binding(_) => {
                // Not every binding has a statement, such as one that a pattern binds
                if self.calls[id.0].bindings.contains_key(&symbol)
                    || self.local(id, symbol).is_none()
                {
                    self.visit_binding(id, symbol);
                }

                self.local(id, symbol).unwrap_or_default()
            }
            Symbol::Parameter(_) => self.local(id, symbol).unwrap_or_default(),
            Symbol::Unresolved | Symbol::Module(_) | Symbol::Builtin(_) => Contents::default(),
        }
    }

    fn visit_at(&mut self, id: CallId, hir: HirId, path: &[TypePath], contents: &mut Contents) {
        contents.extend(&self.visit(id, hir).at(path));
    }

    /// The contents of the part of the value that's at the path.
    fn visit_part(&mut self, id: CallId, hir: HirId, value: HirId, path: &[TypePath]) -> Contents {
        let value = self.visit(id, value);
        let contents = self.part_of(&value, path);
        let ty = self.db.hir_type(hir);
        let mut contents = self.narrow(contents, hir, ty);
        self.apply_type(&mut contents, ty);
        contents
    }

    /// The contents of the part of a value that's at the path. What's known of something from
    /// outside of the program is the type of that part of it.
    fn part_of(&mut self, value: &Contents, path: &[TypePath]) -> Contents {
        if path.is_empty() {
            return value.clone();
        }

        let mut contents = Contents::default();

        for (source, position) in value.iter() {
            let Some((position, inner)) = position.part(path) else {
                continue;
            };

            if let Source::Unknown(types) = source
                && position == Position::default()
            {
                let types = self.unknown_types[types].clone();
                let types = types_at_path(self.db.types(), &types, &steps(inner));
                contents.extend(&self.unknown_of(types));
            } else {
                contents.insert(source, &position);
            }
        }

        contents
    }

    /// Leaves out what could be anywhere in a value if its type says that there isn't a function in
    /// it. That's only relied on if it isn't known where the function is, since a cast that isn't
    /// checked can be wrong.
    fn apply_type(&mut self, contents: &mut Contents, ty: Option<TypeId>) {
        if contents.iter().any(|(_, position)| position.within)
            && ty.is_some_and(|ty| !self.may_contain_function(ty))
        {
            contents.retain(|position| !position.within);
        }
    }

    /// Leaves out the functions in the node's value that the type it's narrowed to rules out, such
    /// as the ones in the other variants of an enum. A type that already said that there isn't a
    /// function where there's one can only be from a cast that isn't checked, so that isn't relied
    /// on.
    fn narrow(&mut self, contents: Contents, hir: HirId, narrowed: Option<TypeId>) -> Contents {
        let Some(narrowed) = narrowed.filter(|_| !contents.is_empty()) else {
            return contents;
        };

        // It's the same each time that the node is evaluated
        let index = if let Some(&index) = self.narrowing_ids.get(&(hir, narrowed)) {
            index
        } else {
            let index = self.add_narrowing(hir, narrowed);
            self.narrowing_ids.insert((hir, narrowed), index);
            index
        };
        let Some(index) = index else {
            return contents;
        };

        let mut kept = Contents::default();

        for (source, position) in contents.iter() {
            let narrowing = &mut self.narrowings[index];

            if let Source::Unknown(types) = source
                && *position == Position::default()
                && self.unknown_types[types] == narrowing.declared
            {
                let types = narrowing.narrowed.clone();
                kept.extend(&self.unknown_of(types));
                continue;
            }

            let is_ruled_out = if let Some(&is_ruled_out) = narrowing.is_ruled_out.get(position) {
                is_ruled_out
            } else {
                let is_ruled_out = rules_out_function(
                    self.db.types_mut(),
                    self.builtins,
                    &mut self.struct_checks,
                    &narrowing.declared,
                    &narrowing.narrowed,
                    &FunctionPosition {
                        path: &position.path,
                        is_anywhere: position.within,
                        structs: &position.structs,
                    },
                );
                narrowing
                    .is_ruled_out
                    .insert(position.clone(), is_ruled_out);
                is_ruled_out
            };

            if !is_ruled_out {
                kept.insert(source, position);
            }
        }

        kept
    }

    /// The types that the node's value has before and after it's narrowed, if it is.
    fn add_narrowing(&mut self, hir: HirId, narrowed: TypeId) -> Option<usize> {
        let (declared, path) = if self.db.hir_type(hir) == Some(narrowed) {
            self.declared_type(hir)
        } else {
            self.type_of(hir)
        }?;

        let declared = self.substituted(declared);
        let declared = types_at_path(self.db.types(), &[declared], &steps(&path));
        let narrowed = vec![self.substituted(narrowed)];

        (declared != narrowed).then(|| {
            self.narrowings.push(Narrowing {
                declared,
                narrowed,
                is_ruled_out: HashMap::new(),
            });
            self.narrowings.len() - 1
        })
    }

    /// The type of the node, or if it isn't recorded, which it isn't for the guards of a `match` or
    /// the values of patterns, the type that it was declared with.
    fn type_of(&self, hir: HirId) -> Option<(TypeId, Vec<TypePath>)> {
        match self.db.hir_type(hir) {
            Some(ty) => Some((ty, Vec::new())),
            None => self.declared_type(hir),
        }
    }

    /// The type that the node has if it isn't narrowed, for one that reads a symbol or a part of a
    /// value: the type of what it's read from, and the path to it in that.
    fn declared_type(&self, hir: HirId) -> Option<(TypeId, Vec<TypePath>)> {
        let (value, path) = match self.db.hir(hir) {
            Hir::Reference(symbol) => {
                return match self.db.symbol(*symbol) {
                    Symbol::Parameter(parameter) => Some((parameter.ty, Vec::new())),
                    Symbol::Binding(binding) => Some((binding.value.ty, Vec::new())),
                    _ => None,
                };
            }
            Hir::FieldAccess(FieldAccess {
                value,
                kind: FieldKind::Path(path),
                ..
            }) => (*value, path.clone()),
            Hir::Unary(UnaryOp::First, value) => (*value, vec![TypePath::First]),
            Hir::Unary(UnaryOp::Rest, value) => (*value, vec![TypePath::Rest]),
            _ => return None,
        };

        let (ty, outer) = self.type_of(value)?;
        Some((ty, [outer, path].concat()))
    }

    fn visit_call(&mut self, id: CallId, call: &FunctionCall) -> Contents {
        let arguments: Vec<Contents> = call.args.iter().map(|&arg| self.visit(id, arg)).collect();

        if let Hir::Reference(symbol) = *self.db.hir(self.db.without_casts(call.function))
            && let Symbol::Function(function) = self.db.symbol(symbol)
        {
            // A loop captures the values of the call it's in, like a lambda does
            let parents = if function.kind == FunctionKind::Loop {
                self.loop_parents(id, symbol)
            } else {
                Vec::new()
            };
            let program = self.program_of(id);
            let key = self.call_key(program, symbol, parents, &arguments, call.nil_terminated);
            return self.returned_from(id, key);
        }

        let mut returned = Contents::default();

        for (source, is_within) in self.visit(id, call.function).called() {
            match source {
                Source::Function(value) => {
                    let program = self.program_of_call(value);
                    let key = self.call_key(
                        program,
                        value.function,
                        value.parent.into_iter().collect(),
                        &arguments,
                        call.nil_terminated,
                    );
                    returned.extend(&self.returned_from(id, key));
                }
                Source::Unknown(types) => {
                    returned.extend(&self.call_unknown(id, types, is_within, call, &arguments));
                }
            }
        }

        returned
    }

    /// Calls a function from outside of the program, or one that's somewhere in a value from there,
    /// which only the types are known of.
    fn call_unknown(
        &mut self,
        id: CallId,
        types: usize,
        is_within: bool,
        call: &FunctionCall,
        arguments: &[Contents],
    ) -> Contents {
        let types = self.unknown_types[types].clone();
        let mut functions = function_types(self.db.types(), &types, is_within);

        // It's only known what it's called as if it can be something else, such as `Any`
        if (functions.is_empty()
            || can_be_opaque(self.db.types_mut(), self.builtins, &types, is_within))
            && let Some(ty) = self.db.hir_type(call.function)
        {
            let ty = self.substituted(ty);
            functions.extend(function_types(self.db.types(), &[ty], false));
        }

        let mut returned = Contents::default();

        for function in functions {
            let parameters: Vec<TypeId> = function.param_types().collect();

            for (index, path, contents) in passed_as(
                arguments,
                call.nil_terminated,
                parameters.len(),
                function.nil_terminated,
            ) {
                self.pass_outside(id, contents.at(&path), parameters[index]);
            }

            returned.extend(&self.unknown_of(vec![function.ret]));
        }

        returned
    }

    /// Passes something as the type, which has been substituted, to a function that isn't known.
    fn pass_outside(&mut self, id: CallId, contents: Contents, ty: TypeId) {
        if !contents.is_empty() {
            let key = CallKey {
                program: None,
                code: Code::Outside(ty),
                parents: Vec::new(),
                arguments: vec![contents],
            };
            self.returned_from(id, key);
        }
    }

    fn evaluate_outside(&mut self, id: CallId, ty: TypeId) {
        let contents = self.calls[id.0].key.arguments[0].clone();
        self.inspect(&contents, Inspection::Parameter(ty));

        for (source, position) in contents.iter() {
            let Source::Function(value) = source else {
                continue;
            };

            let key = CallKey {
                program: self.program_of_call(value),
                code: Code::Symbol(value.function),
                parents: value.parent.into_iter().collect(),
                arguments: self.unknown_arguments(value.function),
            };
            let returned = self.returned_from(id, key);

            if returned.is_empty() {
                continue;
            }

            // What the function returns can be inspected too, unless the type says that it's a
            // function. It can be anything if the type doesn't say what's done with this one.
            let is_any = self.is_inspected(position, Inspection::Parameter(ty));
            let arena = self.db.types();
            let types = types_at_path(arena, &[ty], &position.path);
            let return_types = function_types(arena, &types, position.within)
                .into_iter()
                .map(|function| function.ret)
                .chain(is_any.then_some(self.builtins.permissive_any));

            for return_type in return_types {
                self.pass_outside(id, returned.clone(), return_type);
            }
        }
    }

    /// The calls that the loop is made in: the call that starts it, or if it's the loop calling
    /// itself, the ones that it was already made in.
    fn loop_parents(&self, id: CallId, symbol: SymbolId) -> Vec<CallId> {
        let key = &self.calls[id.0].key;

        if key.code == Code::Symbol(symbol) {
            key.parents.clone()
        } else {
            vec![id]
        }
    }

    fn call_key(
        &self,
        program: Program,
        symbol: SymbolId,
        parents: Vec<CallId>,
        arguments: &[Contents],
        nil_terminated: bool,
    ) -> CallKey {
        let mut passed = self.no_arguments(symbol);

        if let Symbol::Function(function) = self.db.symbol(symbol) {
            for (index, path, contents) in passed_as(
                arguments,
                nil_terminated,
                function.parameters.len(),
                function.nil_terminated,
            ) {
                passed[index].extend(&contents.at(&path));
            }
        }

        CallKey {
            program,
            code: Code::Symbol(symbol),
            parents,
            arguments: passed,
        }
    }

    fn program_of(&self, id: CallId) -> Program {
        self.calls[id.0].key.program
    }

    /// Whether the function's value is the program that the function is built as.
    fn is_own_program(&self, value: FunctionValue) -> bool {
        value.program != Some(value.function) && self.db.program_constant(value.function).is_some()
    }

    /// The program that a call to the value evaluates the function in.
    fn program_of_call(&self, value: FunctionValue) -> Program {
        if self.is_own_program(value) {
            self.db
                .uses_itself(value.function)
                .then_some(value.function)
        } else {
            value.program
        }
    }

    fn function_value(
        &mut self,
        id: CallId,
        function: SymbolId,
        reference: HirId,
        is_lambda: bool,
    ) -> Contents {
        let value = FunctionValue {
            function,
            reference,
            program: self.program_of(id),
            parent: is_lambda.then_some(id),
        };

        self.references.insert(reference);

        // It's a part of the program even if it isn't known to be called
        let program = self.program_of_call(value);
        let arguments = self.no_arguments(function);
        self.call(CallKey {
            program,
            code: Code::Symbol(function),
            parents: value.parent.into_iter().collect(),
            arguments,
        });

        Contents::new(Source::Function(value), Position::default())
    }

    /// Records the functions in the value that aren't the program they're built as, if the
    /// inspection can tell.
    fn inspect(&mut self, contents: &Contents, inspection: Inspection<'_>) {
        for (&source, positions) in contents.0.iter() {
            let Source::Function(value) = source else {
                continue;
            };

            if self.is_own_program(value) {
                self.evaluate_built_program(value, positions, inspection);
                continue;
            }

            // The same reference can be in the function's own program and others
            let is_recursive = value.program == Some(value.function);
            let is_found = self
                .exposed
                .get(&value.reference)
                .is_some_and(|found| !is_recursive || found.program == Some(found.function));

            if is_found
                || !is_candidate(self.db, value.function)
                || !positions
                    .iter()
                    .any(|position| self.is_inspected(position, inspection))
            {
                continue;
            }

            self.exposed.insert(value.reference, value);
        }
    }

    /// A function whose program is hashed is usually a puzzle of its own, so it can be called from
    /// outside of this one, like an entrypoint. A guard counts too, since that's how a tree hash
    /// that isn't an operator goes through it.
    fn evaluate_built_program(
        &mut self,
        value: FunctionValue,
        positions: &BTreeSet<Position>,
        inspection: Inspection<'_>,
    ) {
        if self.built_programs.contains(&value.function)
            || !positions
                .iter()
                .any(|position| self.is_inspected(position, inspection))
        {
            return;
        }

        self.built_programs.insert(value.function);

        let program = self.program_of_call(value);
        let arguments = self.unknown_arguments(value.function);
        self.call(CallKey {
            program,
            code: Code::Symbol(value.function),
            parents: Vec::new(),
            arguments,
        });
    }

    fn is_inspected(&mut self, position: &Position, inspection: Inspection<'_>) -> bool {
        // A value that's one variant of an enum isn't any of the others
        let variants: Vec<(usize, TypeId, Vec<TypeId>)> = position
            .structs
            .iter()
            .filter_map(|&(depth, variant)| {
                let ty = self.db.enum_of(Declaration::Type(variant))?;
                Some((depth, variant, self.db.enum_variants(ty)?.to_vec()))
            })
            .collect();
        let is_other_variant = |depth: usize, ty: TypeId| {
            variants
                .iter()
                .any(|(at, variant, all)| *at == depth && *variant != ty && all.contains(&ty))
        };

        // A function that could be anywhere in what's at the path is only looked at where the type
        // doesn't say that it's a function, since that would be an error for a guard
        match inspection {
            Inspection::All => true,
            Inspection::Guard(ty, check) => {
                let ty = ty.filter(|_| position.within);
                let ty = ty.map(|ty| self.substituted(ty));
                let types = self.db.types_mut();
                checks_opaque_value(types, self.builtins, ty, &position.path, check)
            }
            Inspection::Parameter(ty) => {
                let ty = self.substituted(ty);
                let types = self.db.types_mut();
                let path = &position.path;

                if position.within {
                    contains_opaque_value(types, self.builtins, ty, path, &is_other_variant)
                } else {
                    !is_function_at(types, self.builtins, ty, path, &is_other_variant)
                }
            }
        }
    }

    fn exposed_programs(&self) -> Vec<ExposedProgram> {
        let recursive: HashSet<SymbolId> = self
            .exposed
            .values()
            .filter(|value| value.program == Some(value.function))
            .map(|value| value.function)
            .collect();

        self.references
            .iter()
            .filter_map(|reference| {
                let value = self.exposed.get(reference)?;

                let kind = if value.program == Some(value.function) {
                    ExposedProgramKind::Recursive
                } else if recursive.contains(&value.function) {
                    // It's fixed along with the one in the function's own program
                    return None;
                } else {
                    ExposedProgramKind::Cyclic(self.mutual_value(value.function))
                };

                Some(ExposedProgram {
                    function: value.function,
                    reference: *reference,
                    kind,
                })
            })
            .collect()
    }

    /// Another function that the function uses as a value, and that uses it as a value, which is
    /// why it doesn't have a program constant.
    fn mutual_value(&self, function: SymbolId) -> SymbolId {
        find_value_references(self.db, [function])
            .into_iter()
            .filter(|&other| {
                other != function && find_value_references(self.db, [other]).contains(&function)
            })
            .min()
            .expect("a function without a program constant is in a cycle")
    }
}

impl CallKey {
    fn without_arguments(program: Program, code: Code) -> Self {
        Self {
            program,
            code,
            parents: Vec::new(),
            arguments: Vec::new(),
        }
    }
}

impl Position {
    fn anywhere() -> Self {
        Self {
            within: true,
            ..Self::default()
        }
    }

    /// Where the same thing is in a value that has this one at the path.
    fn at(&self, path: &[TypePath]) -> Self {
        Self {
            path: [steps(path), self.path.clone()].concat(),
            within: self.within,
            structs: self
                .structs
                .iter()
                .map(|&(depth, ty)| (depth + path.len(), ty))
                .collect(),
        }
    }

    /// Where the same thing is in the part of the value that's at the path, if it's in it. The rest
    /// of the path is returned too if it leads to a part of the thing itself. If that's a function,
    /// its type is wrong, so the part is treated as the function.
    fn part<'a>(&self, path: &'a [TypePath]) -> Option<(Self, &'a [TypePath])> {
        let mut index = 0;
        let mut read = 0;
        let mut is_after_rest = false;

        for &part in path {
            match self.path.get(index) {
                None => break,
                Some(&step) if step == PathStep::Part(part) => {
                    index += 1;
                    is_after_rest = false;
                }
                Some(PathStep::Rests) if part == TypePath::Rest => is_after_rest = true,
                Some(PathStep::Rests) => {
                    index += 2;
                    is_after_rest = false;
                }
                Some(PathStep::Part(_)) => return None,
            }

            read += 1;
        }

        let structs = self
            .structs
            .iter()
            .filter(|&&(depth, _)| {
                read == path.len() && (depth > index || depth == index && !is_after_rest)
            })
            .map(|&(depth, ty)| (depth - index, ty))
            .collect();

        let position = Self {
            path: self.path[index..].to_vec(),
            within: self.within,
            structs,
        };
        Some((position, &path[read..]))
    }

    fn rests(&self) -> Rests {
        let mut rests = vec![(0, false)];

        for step in &self.path {
            let (count, is_more) = rests.last_mut().expect("it's never empty");

            match step {
                PathStep::Part(TypePath::First) => rests.push((0, false)),
                PathStep::Part(TypePath::Rest) => *count += 1,
                PathStep::Rests => *is_more = true,
            }
        }

        rests
    }

    fn structs_after_first(&self) -> Vec<(usize, usize, TypeId)> {
        self.structs
            .iter()
            .map(|&(depth, ty)| {
                let before = &self.path[..depth];
                let is_first = |&step: &PathStep| step == PathStep::Part(TypePath::First);
                let steps = before.iter().rev().take_while(|step| !is_first(step));
                let firsts = before.iter().filter(|step| is_first(step));
                (firsts.count(), steps.count(), ty)
            })
            .collect()
    }

    /// Whether it could be in any item of a list.
    fn has_rests(&self) -> bool {
        self.path.contains(&PathStep::Rests)
    }

    /// Whether everywhere that the other position could be is somewhere that this one could be,
    /// which it always is for the ones that this one was merged from.
    fn covers(&self, other: &Self) -> bool {
        if !self.within && !self.has_rests() {
            return self == other;
        }

        if other.within && !self.within {
            return false;
        }

        let mut depth = 0;
        let mut depths = vec![0];
        let mut path = self.path.iter();

        while let Some(step) = path.next() {
            if *step == PathStep::Rests {
                depth += other.path[depth..]
                    .iter()
                    .take_while(|&&step| step != PathStep::Part(TypePath::First))
                    .count();
                depths.push(depth);

                let first = path.next();
                debug_assert_eq!(first, Some(&PathStep::Part(TypePath::First)));

                if depth == other.path.len() {
                    return false;
                }
            } else if other.path.get(depth) != Some(step) {
                return false;
            }

            depth += 1;
            depths.push(depth);
        }

        (self.within || depth == other.path.len())
            && self
                .structs
                .iter()
                .all(|&(depth, ty)| other.structs.contains(&(depths[depth], ty)))
    }

    /// The position with other rests before each of the first parts on its path, and after the last
    /// of them. They have to include the ones that it has.
    fn with_rests(&self, rests: &Rests) -> Self {
        let mut position = Self {
            path: Vec::new(),
            within: self.within,
            structs: Vec::new(),
        };
        let structs = self.structs_after_first();
        let last = rests.len() - 1;

        for (firsts, &(count, is_more)) in rests.iter().enumerate() {
            for &(before, steps, ty) in &structs {
                // Past the steps that are always taken, it isn't known where it is
                if before == firsts && steps <= count {
                    position.structs.push((position.path.len() + steps, ty));
                }
            }

            position
                .path
                .extend(iter::repeat_n(PathStep::Part(TypePath::Rest), count));

            if firsts < last {
                if is_more {
                    position.path.push(PathStep::Rests);
                }

                position.path.push(PathStep::Part(TypePath::First));
            } else if is_more {
                // It's a tail of the list
                position.within = true;
            }
        }

        position
    }

    /// Makes the path short enough to follow. If it's deep because it's far along a list, it's in
    /// any of the later items of that list instead. The first ones are left out, since they're the
    /// other fields if the list is at the end of a struct.
    fn shorten(&self, max: usize) -> Self {
        let mut position = self.clone();

        while position.path.len() > max {
            let mut rests = position.rests();
            let (_, items) = rests.split_last_mut().expect("it's never empty");

            // The first of the longest ones
            match items.iter_mut().rev().max_by_key(|(count, _)| *count) {
                Some(longest) if *longest > (1, false) => *longest = (longest.0 / 2, true),
                _ => return Self::anywhere(),
            }

            position = position.with_rests(&rests);
        }

        position
    }

    /// Stops telling the items of lists apart until there are few enough positions, if that's
    /// possible. Lists can be in the items of others, so this merges one level of them at a time if
    /// it can, starting with the one that it helps the most for.
    ///
    /// Structs are lists of their fields too. Those are only merged, and so are the tails of a list
    /// or more than one level at once, if there are more than the maximum otherwise.
    fn merge_items(positions: &mut BTreeSet<Self>, target: usize, max: usize) {
        while positions.len() > target {
            let shapes: Vec<Shape> = positions.iter().map(Self::shape).collect();
            let level = most_mergeable(&shapes);

            if positions.len() <= max && level.is_none_or(|level| level.kind != LevelKind::Items) {
                return;
            }

            // The ones that are the same other than the rests that are merged
            let mut groups: BTreeMap<Shape, (&Self, Rests)> = BTreeMap::new();

            for (position, shape) in positions.iter().zip(shapes) {
                let rests = shape.rests.clone();
                let mut kept = shape;

                for index in 0..rests.len() {
                    if level.is_none_or(|level| level == kept.level(index)) {
                        kept.rests[index] = (0, false);
                    }
                }

                match groups.entry(kept) {
                    Entry::Vacant(entry) => {
                        entry.insert((position, rests));
                    }
                    Entry::Occupied(mut entry) => {
                        for (merged, other) in entry.get_mut().1.iter_mut().zip(rests) {
                            if *merged != other {
                                *merged = (merged.0.min(other.0), true);
                            }
                        }
                    }
                }
            }

            let mut merged = BTreeSet::new();

            for (position, rests) in groups.into_values() {
                let position = position.with_rests(&rests);

                if !position.is_covered(&merged) {
                    Self::add(&mut merged, position);
                }
            }

            if merged.len() == positions.len() {
                return;
            }

            *positions = merged;
        }
    }

    fn shape(&self) -> Shape {
        Shape {
            rests: self.rests(),
            within: self.within,
            structs: self.structs_after_first(),
        }
    }

    /// Whether one of the positions covers this one.
    fn is_covered(&self, positions: &BTreeSet<Self>) -> bool {
        positions.contains(self) || positions.iter().any(|other| other.covers(self))
    }

    /// Adds a position that isn't covered by the others.
    fn add(positions: &mut BTreeSet<Self>, mut position: Self) {
        // Adding to the front of a list that's been merged would never settle otherwise
        while let Some(joined) = positions
            .iter()
            .find_map(|other| position.join(other).or_else(|| other.join(&position)))
        {
            position = joined;
        }

        if position.within || position.has_rests() {
            positions.retain(|other| !position.covers(other));
        }

        positions.insert(position);
    }

    /// The position that's exactly either of them, if this one is in an item of a list, and the
    /// other is in the same place in any of the items after that: `f` and `r*f` are `*f`.
    fn join(&self, after: &Self) -> Option<Self> {
        if after.path.len() != self.path.len() + 2 || self.within != after.within {
            return None;
        }

        let (item, _) = iter::zip(&self.path, &after.path)
            .enumerate()
            .find(|(_, (step, after))| step != after)?;

        let moved = |by: usize| {
            self.structs
                .iter()
                .map(move |&(depth, ty)| (if depth > item { depth + by } else { depth }, ty))
        };

        if self.path[item] != PathStep::Part(TypePath::First)
            || after.path[item..item + 2] != [PathStep::Part(TypePath::Rest), PathStep::Rests]
            || self.path[item..] != after.path[item + 2..]
            || !moved(2).eq(after.structs.iter().copied())
        {
            return None;
        }

        let mut path = self.path.clone();
        path.insert(item, PathStep::Rests);

        Some(Self {
            path,
            within: self.within,
            structs: moved(1).collect(),
        })
    }
}

impl Shape {
    fn level(&self, index: usize) -> Level {
        let kind = if index + 1 == self.rests.len() {
            LevelKind::Tail
        } else if self.structs.iter().any(|&(firsts, _, _)| firsts == index) {
            LevelKind::Fields
        } else {
            LevelKind::Items
        };

        Level { kind, index }
    }

    /// The index of the only rests that aren't the same, if the positions are the same otherwise.
    fn only_difference(&self, other: &Self) -> Option<usize> {
        if self.rests.len() != other.rests.len()
            || self.within != other.within
            || self.structs != other.structs
        {
            return None;
        }

        let mut different =
            (0..self.rests.len()).filter(|&index| self.rests[index] != other.rests[index]);
        let index = different.next()?;
        different.next().is_none().then_some(index)
    }
}

/// The level that the most positions can be merged for if they're only different there, out of the
/// ones where it loses the least.
fn most_mergeable(shapes: &[Shape]) -> Option<Level> {
    let mut counts: BTreeMap<Level, usize> = BTreeMap::new();

    for (position, shape) in shapes.iter().enumerate() {
        let indices: BTreeSet<usize> = shapes[..position]
            .iter()
            .filter_map(|previous| shape.only_difference(previous))
            .collect();

        for index in indices {
            *counts.entry(shape.level(index)).or_default() += 1;
        }
    }

    counts
        .into_iter()
        .min_by_key(|&(level, count)| (level.kind, Reverse(count), level.index))
        .map(|(level, _)| level)
}

impl Contents {
    fn new(source: Source, position: Position) -> Self {
        Self(Rc::new(BTreeMap::from([(
            source,
            BTreeSet::from([position]),
        )])))
    }

    fn is_empty(&self) -> bool {
        self.0.is_empty()
    }

    fn iter(&self) -> impl Iterator<Item = (Source, &Position)> {
        self.0.iter().flat_map(|(&source, positions)| {
            positions.iter().map(move |position| (source, position))
        })
    }

    /// How much work it is to go through it. The positions of the same thing are compared with each
    /// other too.
    fn size(&self) -> usize {
        self.0
            .values()
            .map(|positions| {
                let steps: usize = positions.iter().map(|p| 1 + p.path.len()).sum();
                steps * (1 + positions.len() / 8)
            })
            .sum()
    }

    /// Adds everything in the others, and returns whether there was anything new.
    fn extend(&mut self, others: &Self) -> bool {
        if others.is_empty() || Rc::ptr_eq(&self.0, &others.0) {
            return false;
        }

        if self.is_empty() {
            *self = others.clone();
            return true;
        }

        // Most of them are usually the same, and both are in order
        let mut own = self.0.iter().peekable();
        let mut different = Vec::new();

        for (source, positions) in others.0.iter() {
            while own.next_if(|(other, _)| *other < source).is_some() {}

            if own.peek() != Some(&(source, positions)) {
                different.push((*source, positions));
            }
        }

        let mut has_changed = false;

        for (source, positions) in different {
            for position in positions {
                has_changed |= self.insert(source, position);
            }
        }

        has_changed
    }

    fn insert(&mut self, source: Source, position: &Position) -> bool {
        let position = position.shorten(MAX_DEPTH);

        if let Some(positions) = self.0.get(&source)
            && position.is_covered(positions)
        {
            return false;
        }

        let positions = Rc::make_mut(&mut self.0).entry(source).or_default();
        Position::add(positions, position);

        if positions.len() > MAX_POSITIONS {
            Position::merge_items(positions, MERGED_POSITIONS, MAX_POSITIONS);
        }

        if positions.len() > MAX_POSITIONS {
            *positions = BTreeSet::from([Position::anywhere()]);
        }

        true
    }

    /// Stops telling apart where something is if it's in more than one place, other than different
    /// items of a list, or deep in the value.
    fn simplify(&mut self) {
        let is_simple = |positions: &BTreeSet<Position>| {
            positions.len() == 1
                && positions
                    .iter()
                    .all(|position| position.path.len() <= MAX_SIMPLE_DEPTH)
        };

        if self.0.values().all(is_simple) {
            return;
        }

        for positions in Rc::make_mut(&mut self.0).values_mut() {
            if !is_simple(positions) {
                Position::merge_items(positions, 1, 1);
            }

            if !is_simple(positions) {
                *positions = BTreeSet::from([Position::anywhere()]);
            }
        }
    }

    fn retain(&mut self, mut keep: impl FnMut(&Position) -> bool) {
        Rc::make_mut(&mut self.0).retain(|_, positions| {
            positions.retain(&mut keep);
            !positions.is_empty()
        });
    }

    fn map(&self, mut f: impl FnMut(&Position) -> Option<Position>) -> Self {
        let mut contents = Self::default();

        for (source, position) in self.iter() {
            if let Some(position) = f(position) {
                contents.insert(source, &position);
            }
        }

        contents
    }

    /// The contents of a value that has this one at the path.
    fn at(&self, path: &[TypePath]) -> Self {
        if path.is_empty() {
            return self.clone();
        }

        self.wrap(|position| position.at(path))
    }

    /// The contents of the part of the value that's at the path.
    fn part(&self, path: &[TypePath]) -> Self {
        if path.is_empty() {
            return self.clone();
        }

        self.map(|position| position.part(path).map(|(position, _)| position))
    }

    /// The contents of the struct or enum variant with the semantic type that has the fields.
    fn in_struct(&self, semantic: TypeId) -> Self {
        self.wrap(|position| {
            let mut position = position.clone();
            position.structs.insert(0, (0, semantic));
            position
        })
    }

    /// Like [`Self::map`], for changing each position in the same way, so they're still different.
    fn wrap(&self, f: impl Fn(&Position) -> Position) -> Self {
        let is_deep = |position: &Position| position.path.len() > MAX_DEPTH;
        let mut contents = BTreeMap::new();

        for (&source, positions) in self.0.iter() {
            let positions: BTreeSet<Position> = positions.iter().map(&f).collect();

            if positions.iter().any(is_deep) {
                return self.map(|position| Some(f(position)));
            }

            contents.insert(source, positions);
        }

        Self(Rc::new(contents))
    }

    /// What the value can be, rather than have in it, and whether that's only because it isn't
    /// known where it is.
    fn called(&self) -> Vec<(Source, bool)> {
        self.0
            .iter()
            .filter_map(|(&source, positions)| {
                let mut called = positions
                    .iter()
                    .filter(|position| position.path.is_empty())
                    .peekable();
                called.peek()?;
                Some((source, called.all(|position| position.within)))
            })
            .collect()
    }
}

/// The index of the parameter that each argument of a call is passed as, and the path to it in the
/// value of the parameter. The arguments after the fixed parameters are in a list for the last one,
/// if the parameters aren't nil terminated. A list that's spread before the end of the fixed ones,
/// which only an unchecked cast allows, has the arguments for the rest of them.
fn passed_as(
    arguments: &[Contents],
    nil_terminated: bool,
    parameters: usize,
    nil_terminated_parameters: bool,
) -> Vec<(usize, Vec<TypePath>, Contents)> {
    let fixed = if nil_terminated_parameters {
        parameters
    } else {
        parameters.saturating_sub(1)
    };
    let mut passed = Vec::new();

    for (index, contents) in arguments.iter().enumerate() {
        let is_tail = !nil_terminated && index + 1 == arguments.len();

        if index >= fixed {
            if fixed < parameters {
                passed.push((fixed, item_path(index - fixed, is_tail), contents.clone()));
            }
        } else if is_tail {
            for parameter in index..parameters {
                let path = item_path(parameter - index, parameter == fixed);
                passed.push((parameter, Vec::new(), contents.part(&path)));
            }
        } else {
            passed.push((index, Vec::new(), contents.clone()));
        }
    }

    passed
}

/// Whether the node reads a part of a value.
fn is_part(hir: &Hir) -> bool {
    matches!(
        hir,
        Hir::FieldAccess(_) | Hir::Unary(UnaryOp::First | UnaryOp::Rest, _)
    )
}

/// The path to an item of a list, or to everything from it on.
fn item_path(index: usize, is_tail: bool) -> Vec<TypePath> {
    let mut path = vec![TypePath::Rest; index];

    if !is_tail {
        path.push(TypePath::First);
    }

    path
}

fn steps(path: &[TypePath]) -> Vec<PathStep> {
    path.iter().copied().map(PathStep::Part).collect()
}

/// A check of what's at the path in a value.
fn check_at(check: Check, path: &[TypePath]) -> Check {
    path.iter().rev().fold(check, |check, step| match step {
        TypePath::First => Check::Pair(Box::new(check), Box::new(Check::None)),
        TypePath::Rest => Check::Pair(Box::new(Check::None), Box::new(check)),
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A position from its steps: `f` for the first part, `r` for the rest and `*` for any number
    /// of rests, and `.` at the end if it could be anywhere in what's there.
    fn position(text: &str) -> Position {
        let path = text.trim_end_matches('.');
        Position {
            path: path
                .chars()
                .map(|step| match step {
                    'f' => PathStep::Part(TypePath::First),
                    'r' => PathStep::Part(TypePath::Rest),
                    _ => PathStep::Rests,
                })
                .collect(),
            within: path != text,
            structs: Vec::new(),
        }
    }

    fn positions(texts: &[&str]) -> BTreeSet<Position> {
        texts.iter().map(|text| position(text)).collect()
    }

    fn merged(positions: &BTreeSet<Position>, max: usize) -> BTreeSet<Position> {
        let mut merged = positions.clone();
        Position::merge_items(&mut merged, max, max);

        for position in positions {
            assert!(
                merged.iter().any(|merged| merged.covers(position)),
                "{position:?} isn't in {merged:?}"
            );
        }

        merged
    }

    #[test]
    fn items_of_lists_are_merged() {
        for (from, max, to) in [
            (&["f", "rf", "rrf"][..], 1, &["*f"][..]),
            (&["rf", "rrrf"], 1, &["r*f"]),
            (&["*f", "r*f"], 1, &["*f"]),
            // Where it is in the item is the same for all of them
            (&["frrf", "rfrrf", "rrfrrf"], 1, &["*frrf"]),
            (&["fr", "rfr", "ff", "rff"], 1, &["*fr", "*ff"]),
            // Two fields of each item have it, or each item of the lists in two fields
            (&["ff", "frrf", "rff", "rfrrf"], 3, &["*ff", "*frrf"]),
            (
                &["ff", "frf", "frrf", "rrff", "rrfrf", "rrfrrf"],
                3,
                &["f*f", "rrf*f"],
            ),
            (&["ff", "frrf", "rff", "rfrrf"], 1, &["*f*f"]),
            // No level is the only difference
            (&["frf", "rff"], 1, &["*f*f"]),
            // One item, and any of the ones after it
            (&["f", "r*f"], 1, &["*f"]),
            // There are few enough already
            (&["f", "rf", "rrf"], 3, &["f", "rf", "rrf"]),
            // The function is a tail of the list
            (&["r", "rr"], 1, &["r."]),
            (&["r", "rr", "f", "rf"], 3, &["r", "rr", "*f"]),
            (&["f", "ff"], 1, &["f", "ff"]),
        ] {
            assert_eq!(merged(&positions(from), max), positions(to), "{from:?}");
        }
    }

    #[test]
    fn adding_to_the_front_of_a_list_settles() {
        let mut items = positions(&["*f"]);

        items = items
            .iter()
            .map(|item| item.at(&[TypePath::Rest]))
            .collect();
        Position::add(&mut items, position("f"));
        assert_eq!(items, positions(&["*f"]));

        // The item that isn't in either is kept apart
        let mut items = positions(&["rr*f"]);
        Position::add(&mut items, position("f"));
        assert_eq!(items, positions(&["f", "rr*f"]));
        Position::add(&mut items, position("rf"));
        assert_eq!(items, positions(&["*f"]));
    }

    #[test]
    fn deep_positions_are_shortened() {
        for (from, max, to) in [
            ("rrrf", 4, "rrrf"),
            ("rrrrf", 4, "rr*f"),
            ("frrrrfrf", 6, "fr*frf"),
            ("rrfrrrf", 4, "*f*f"),
            ("rr*frrr", 6, "r*frrr"),
            ("rrrfr.", 4, "r*fr."),
            // It isn't deep because of a list
            ("fffff", 4, "."),
            ("rrrrr", 4, "."),
        ] {
            let shortened = position(from).shorten(max);
            assert_eq!(shortened, position(to), "{from}");
            assert!(shortened.covers(&position(from)), "{from}");
        }
    }

    #[test]
    fn merged_positions_cover_only_what_they_could_be() {
        for (merged, other, expected) in [
            ("*f", "rrrf", true),
            ("*f", "rrr", false),
            ("*f", "rfr", false),
            ("r*f", "f", false),
            ("r*f", "rr*f", true),
            ("*fr", "rrfr", true),
            ("*fr", "rrff", false),
            ("r.", "rrf", true),
            ("r.", "f", false),
            ("*f", "rf.", false),
            (".", "*ff", true),
        ] {
            assert_eq!(
                position(merged).covers(&position(other)),
                expected,
                "{merged} {other}"
            );
        }
    }

    #[test]
    fn structs_are_kept_where_every_item_has_them() {
        let mut db = Database::default();
        let ty = db.types_mut().alloc(rue_types::Type::Any);
        let in_struct = |text, depth| Position {
            structs: vec![(depth, ty)],
            ..position(text)
        };

        let items = BTreeSet::from([in_struct("frf", 1), in_struct("rfrf", 2)]);
        assert_eq!(merged(&items, 1), BTreeSet::from([in_struct("*frf", 2)]));
        assert!(in_struct("*frf", 2).covers(&in_struct("rrfrf", 3)));
        assert!(!in_struct("*frf", 2).covers(&in_struct("rrfrf", 2)));
        assert!(position("*frf").covers(&in_struct("rrfrf", 3)));

        // One struct in another
        let nested = |text, depth| Position {
            structs: vec![(depth, ty), (depth + 2, ty)],
            ..position(text)
        };
        let items = BTreeSet::from([nested("frff", 1), nested("rfrff", 2)]);
        assert_eq!(merged(&items, 1), BTreeSet::from([nested("*frff", 2)]));

        // Items are merged rather than the fields of the structs in them, even if there are more
        let fields = ["ff", "frf", "frrf", "rff", "rfrf", "rfrrf"].map(|text| {
            let item = text.find('f').expect("it's in an item") + 1;
            in_struct(text, item)
        });
        let items = ["*ff", "*frf", "*frrf"].map(|text| in_struct(text, 2));
        assert_eq!(merged(&fields.into(), 3), items.into());

        // The fields of a struct next to the list aren't in its items
        let mut positions = positions(&["ff", "frf", "frrf"]);
        positions.extend(["rfff", "rffrf"].map(|text| in_struct(text, 2)));
        let mut expected = positions.clone();
        expected.retain(|position| !position.structs.is_empty());
        expected.insert(position("f*f"));
        assert_eq!(merged(&positions, 3), expected);

        // One item, and any of the ones after it
        for (item, after, joined) in [(1, 3, 2), (0, 0, 0)] {
            let item = in_struct("frf", item);
            let after = in_struct("r*frf", after);
            assert_eq!(item.join(&after), Some(in_struct("*frf", joined)));
        }
        assert_eq!(in_struct("frf", 1).join(&in_struct("r*frf", 0)), None);

        // The part of an item is in the same struct, and the rest of the list isn't
        let part = |position: Position, path: &[TypePath]| position.part(path).unwrap().0;
        assert_eq!(
            part(in_struct("*frf", 2), &[TypePath::Rest, TypePath::First]),
            in_struct("rf", 0)
        );
        assert_eq!(
            part(in_struct("*frf", 0), &[TypePath::Rest]),
            position("*frf")
        );
    }
}
