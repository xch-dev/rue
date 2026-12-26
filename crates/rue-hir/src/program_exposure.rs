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

use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};

use indexmap::IndexSet;
use rue_types::{
    BuiltinTypes, Check, TypeId, TypePath, checks_opaque_value, contains_opaque_value,
    extract_functions, extract_structs, is_function_at, may_contain_function,
};

use crate::{
    Database, FieldAccess, FieldKind, FunctionCall, FunctionKind, FunctionSymbol, Hir, HirId,
    ParameterSymbol, Statement, Symbol, SymbolId, UnaryOp,
    program_value::{find_value_references, is_candidate},
    reachable_body, reachable_statements,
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
    let mut functions: IndexSet<SymbolId> = roots.iter().copied().collect();

    for &root in roots {
        functions.extend(find_value_references(db, root));
    }

    if !functions.iter().any(|&function| db.uses_itself(function)) {
        return Vec::new();
    }

    let mut evaluator = Evaluator::new(db, builtins, true);
    evaluator.evaluate_roots(roots, entrypoints);

    if evaluator.has_given_up() {
        evaluator = Evaluator::new(db, builtins, false);
        evaluator.evaluate_roots(roots, entrypoints);
    }

    evaluator.exposed_programs()
}

/// The program that code is in: the function's own if there is one, for a function that uses itself
/// as a value, and otherwise any other program.
type Program = Option<SymbolId>;

/// How many places in a value the same function can be before they aren't told apart anymore.
const MAX_POSITIONS: usize = 16;

/// How deep in a value a function can be before it isn't told apart from what's next to it.
const MAX_DEPTH: usize = 32;

/// How many calls of the same function in a program are told apart. The rest are evaluated
/// together.
const MAX_CALLS: usize = 256;

/// How many calls of a function that makes lambdas are told apart, which is fewer since the lambdas
/// that each of them makes are different values.
const MAX_CALLS_WITH_LAMBDAS: usize = 16;

/// How much work is done to tell calls apart, which takes a second or two. Past that, every call of
/// a function in the same program is evaluated together instead.
const MAX_STEPS: usize = 5_000_000;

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
    /// A function from outside of the program, such as one in the solution.
    Unknown,
}

/// Where something is in a value.
#[derive(Debug, Default, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
struct Position {
    path: Vec<TypePath>,
    /// Whether it could be anywhere in what's at the path, rather than being all of it.
    within: bool,
    /// The enum variants that it's in, and how much of the path leads to each of them.
    variants: Vec<(usize, TypeId)>,
}

/// The functions that can be in a value, and where they are.
#[derive(Debug, Default, Clone, PartialEq, Eq, Hash)]
struct Contents(BTreeMap<Source, BTreeSet<Position>>);

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
struct CallId(usize);

/// What a call evaluates.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
enum Code {
    /// The body of a function, or the value of a constant.
    Symbol(SymbolId),
    /// A const expression, which is evaluated as a program of its own.
    Const(HirId),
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

struct Evaluator<'a> {
    db: &'a mut Database,
    builtins: &'a BuiltinTypes,
    /// Whether the calls of a function are told apart by what they're given.
    tells_calls_apart: bool,
    /// How many nodes have been evaluated, and how much was in their values.
    steps: usize,
    /// The variants of the same enum as each variant.
    variants: HashMap<TypeId, HashSet<TypeId>>,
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
}

impl<'a> Evaluator<'a> {
    fn new(db: &'a mut Database, builtins: &'a BuiltinTypes, tells_calls_apart: bool) -> Self {
        let variants = db
            .enums()
            .flat_map(|variants| {
                variants
                    .iter()
                    .map(|&variant| (variant, variants.iter().copied().collect()))
            })
            .collect();

        Self {
            db,
            builtins,
            tells_calls_apart,
            steps: 0,
            variants,
            calls: Vec::new(),
            call_ids: HashMap::new(),
            call_counts: HashMap::new(),
            merged_calls: HashMap::new(),
            makes_lambdas: HashSet::new(),
            dependents: HashMap::new(),
            queue: IndexSet::new(),
            references: IndexSet::new(),
            exposed: HashMap::new(),
        }
    }

    fn evaluate_root(&mut self, program: Program, symbol: SymbolId, is_entrypoint: bool) {
        let mut arguments = self.no_arguments(symbol);

        if is_entrypoint {
            for (index, argument) in arguments.iter_mut().enumerate() {
                if let Some(ty) = self.parameter_type(symbol, index) {
                    *argument = self.unknown(ty);
                }
            }
        }

        self.call(CallKey {
            program,
            code: Code::Symbol(symbol),
            parents: Vec::new(),
            arguments,
        });
    }

    fn evaluate_roots(&mut self, roots: &[SymbolId], entrypoints: &HashSet<SymbolId>) {
        for &root in roots {
            let is_entrypoint = entrypoints.contains(&root);
            self.evaluate_root(None, root, is_entrypoint);

            if self.db.uses_itself(root) {
                self.evaluate_root(Some(root), root, is_entrypoint);
            }
        }

        while let Some(call) = self.queue.pop()
            && !self.has_given_up()
        {
            self.run(call);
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

    /// Something of the type that's from outside of the program, which could have any functions in
    /// it that the type allows.
    fn unknown(&mut self, ty: TypeId) -> Contents {
        if may_contain_function(self.db.types_mut(), ty) {
            Contents::new(Source::Unknown, Position::anywhere())
        } else {
            Contents::default()
        }
    }

    /// The call with the key, or the one that it's evaluated as, after evaluating it.
    fn call(&mut self, key: CallKey) -> CallId {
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
            self.run(id);
            return id;
        };

        let merged = &mut self.calls[id.0].key;
        let mut has_changed = false;

        for parent in key.parents {
            if !merged.parents.contains(&parent) {
                merged.parents.push(parent);
                has_changed = true;
            }
        }

        for (merged, argument) in merged.arguments.iter_mut().zip(&key.arguments) {
            has_changed |= merged.extend(argument);
        }

        if has_changed {
            if let Some(function) = self.function_of(id) {
                for parameter in function.parameters.clone() {
                    self.notify(Dependency::Local(id, parameter));
                }
            }

            self.run(id);
        }

        id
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
            Code::Symbol(symbol) => symbol,
        };

        match self.db.symbol(symbol) {
            Symbol::Function(function) if function.kind == FunctionKind::External => {
                let return_type = function.return_type;

                for (index, argument) in self.calls[id.0].key.arguments.clone().iter().enumerate() {
                    if let Some(ty) = self.parameter_type(symbol, index) {
                        self.inspect(argument, Inspection::Parameter(ty));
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
        if self.calls[id.0].returned.extend(contents) {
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
        let mut contents = self.visit(id, value.hir);

        // The type of a field that's bound by a pattern is only recorded in its binding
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
            Hir::Reference(symbol) => match self.db.symbol(symbol) {
                Symbol::Function(_) => self.function_value(id, symbol, hir, false),
                // A constant that's declared can't depend on the program it's in, since it would
                // depend on itself, which is reported where it's declared. The default value of a
                // field is a constant without a name, which can.
                Symbol::Constant(constant) => {
                    let program = self.program_of(id).filter(|_| constant.name.is_none());
                    self.returned_from(id, CallKey::without_arguments(program, symbol))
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
            },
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
                for statement in reachable_statements(&block.statements) {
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

                reachable_body(&block.statements, block.body)
                    .map(|body| self.visit(id, body))
                    .unwrap_or_default()
            }
            Hir::FunctionCall(call) => self.visit_call(id, &call),
            Hir::Const(expr) => self.returned_from(
                id,
                CallKey {
                    program: None,
                    code: Code::Const(expr.value),
                    parents: Vec::new(),
                    arguments: Vec::new(),
                },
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
                let mut contents = Contents::default();

                for (index, value) in initializer.values().enumerate() {
                    let path = shape.path(index).expect("every value is in the shape");
                    self.visit_at(id, value, &path, &mut contents);
                }

                if !contents.is_empty()
                    && let Some(variant) = self.variant_of(initializer.ty)
                {
                    contents = contents.in_variant(variant);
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

    fn visit_at(&mut self, id: CallId, hir: HirId, path: &[TypePath], contents: &mut Contents) {
        contents.extend(&self.visit(id, hir).at(path));
    }

    /// The contents of the part of the value that's at the path.
    fn visit_part(&mut self, id: CallId, hir: HirId, value: HirId, path: &[TypePath]) -> Contents {
        let mut contents = self.visit(id, value).part(path);
        let ty = self.db.hir_type(hir);
        self.apply_type(&mut contents, ty);
        contents
    }

    /// Leaves out what could be anywhere in a value if its type says that there isn't a function in
    /// it. That's only relied on if it isn't known where the function is, since a cast that isn't
    /// checked can be wrong.
    fn apply_type(&mut self, contents: &mut Contents, ty: Option<TypeId>) {
        if !contents.is_empty()
            && ty.is_some_and(|ty| !may_contain_function(self.db.types_mut(), ty))
        {
            contents.retain(|position| !position.within);
        }
    }

    /// The type of the node, or if it isn't recorded, which it isn't for the guards of a `match`,
    /// the type of what it's read from and the path to it in that.
    fn type_of(&self, hir: HirId) -> Option<(TypeId, Vec<TypePath>)> {
        if let Some(ty) = self.db.hir_type(hir) {
            return Some((ty, Vec::new()));
        }

        match self.db.hir(hir) {
            Hir::Reference(symbol) => match self.db.symbol(*symbol) {
                Symbol::Parameter(parameter) => Some((parameter.ty, Vec::new())),
                Symbol::Binding(binding) => Some((binding.value.ty, Vec::new())),
                _ => None,
            },
            Hir::FieldAccess(FieldAccess {
                value,
                kind: FieldKind::Path(path),
                ..
            }) => {
                let (ty, outer) = self.type_of(*value)?;
                Some((ty, [outer.as_slice(), path].concat()))
            }
            _ => None,
        }
    }

    /// The enum variant that the type is, if it's one.
    fn variant_of(&mut self, ty: TypeId) -> Option<TypeId> {
        if self.variants.is_empty() {
            return None;
        }

        let semantic = extract_structs(self.db.types_mut(), ty)?.first()?.semantic;
        self.variants.contains_key(&semantic).then_some(semantic)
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

        for source in self.visit(id, call.function).called() {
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
                Source::Unknown => {
                    returned.extend(&self.call_unknown(call, &arguments));
                }
            }
        }

        returned
    }

    /// Calls a function from outside of the program, which only its type is known of.
    fn call_unknown(&mut self, call: &FunctionCall, arguments: &[Contents]) -> Contents {
        let mut returned = Contents::default();

        let Some(ty) = self.db.hir_type(call.function) else {
            return returned;
        };

        for function in extract_functions(self.db.types_mut(), ty, false) {
            let parameters: Vec<TypeId> = function.param_types().collect();

            for (index, path, contents) in passed_as(
                arguments,
                call.nil_terminated,
                parameters.len(),
                function.nil_terminated,
            ) {
                self.inspect(
                    &contents.at(&path),
                    Inspection::Parameter(parameters[index]),
                );
            }

            returned.extend(&self.unknown(function.ret));
        }

        returned
    }

    /// The calls that the loop is made in: the call that starts it, or if it's the loop calling
    /// itself, the ones that it was already made in.
    fn loop_parents(&self, id: CallId, symbol: SymbolId) -> Vec<CallId> {
        let mut current = id;

        loop {
            let key = &self.calls[current.0].key;

            if key.code == Code::Symbol(symbol) {
                return key.parents.clone();
            }

            // The loop is in the body of a lambda in it if there's one, whichever call made it
            match key.parents.first() {
                Some(&parent) => current = parent,
                None => return vec![id],
            }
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
        for (source, positions) in &contents.0 {
            let &Source::Function(value) = source else {
                continue;
            };

            // The same reference can be in the function's own program and others
            let is_recursive = value.program == Some(value.function);
            let is_found = self
                .exposed
                .get(&value.reference)
                .is_some_and(|found| !is_recursive || found.program == Some(found.function));

            if is_found
                || !is_candidate(self.db, value.function)
                || self.is_own_program(value)
                || !positions
                    .iter()
                    .any(|position| self.is_inspected(position, inspection))
            {
                continue;
            }

            self.exposed.insert(value.reference, value);
        }
    }

    fn is_inspected(&mut self, position: &Position, inspection: Inspection<'_>) -> bool {
        let types = self.db.types_mut();

        // A value that's one variant of an enum isn't any of the others
        let variants = &self.variants;
        let is_other_variant = |depth: usize, ty: TypeId| {
            position.variants.iter().any(|&(at, variant)| {
                at == depth && variant != ty && variants[&variant].contains(&ty)
            })
        };

        // A function that could be anywhere in what's at the path is only looked at where the type
        // doesn't say that it's a function, since that would be an error for a guard
        match inspection {
            Inspection::All => true,
            Inspection::Guard(ty, check) if position.within => {
                checks_opaque_value(types, ty, &position.path, check)
            }
            Inspection::Guard(_, check) => is_checked(check, &position.path),
            Inspection::Parameter(ty) if position.within => {
                contains_opaque_value(types, self.builtins, ty, &position.path, &is_other_variant)
            }
            Inspection::Parameter(ty) => {
                !is_function_at(types, self.builtins, ty, &position.path, &is_other_variant)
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
        find_value_references(self.db, function)
            .into_iter()
            .filter(|&other| {
                other != function && find_value_references(self.db, other).contains(&function)
            })
            .min()
            .expect("a function without a program constant is in a cycle")
    }
}

impl CallKey {
    fn without_arguments(program: Program, symbol: SymbolId) -> Self {
        Self {
            program,
            code: Code::Symbol(symbol),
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
            path: [path, &self.path].concat(),
            within: self.within,
            variants: self
                .variants
                .iter()
                .map(|&(depth, variant)| (depth + path.len(), variant))
                .collect(),
        }
    }

    /// Where the same thing is in the part of the value that's at the path, if it's in it.
    fn part(&self, path: &[TypePath]) -> Option<Self> {
        // A part of the function itself can only be read if its type is wrong, so it's treated as
        // the function
        let rest = match self.path.strip_prefix(path) {
            Some(rest) => rest.to_vec(),
            None if path.starts_with(&self.path) => Vec::new(),
            None => return None,
        };

        Some(Self {
            path: rest,
            within: self.within,
            variants: self
                .variants
                .iter()
                .filter_map(|&(depth, variant)| Some((depth.checked_sub(path.len())?, variant)))
                .collect(),
        })
    }
}

impl Contents {
    fn new(source: Source, position: Position) -> Self {
        Self(BTreeMap::from([(source, BTreeSet::from([position]))]))
    }

    fn is_empty(&self) -> bool {
        self.0.is_empty()
    }

    fn size(&self) -> usize {
        self.0.values().map(BTreeSet::len).sum()
    }

    /// Adds everything in the others, and returns whether there was anything new.
    fn extend(&mut self, others: &Self) -> bool {
        let mut has_changed = false;

        for (&source, positions) in &others.0 {
            for position in positions {
                has_changed |= self.insert(source, position.clone());
            }
        }

        has_changed
    }

    fn insert(&mut self, source: Source, position: Position) -> bool {
        let positions = self.0.entry(source).or_default();
        let anywhere = Position::anywhere();

        if positions.contains(&anywhere) || positions.contains(&position) {
            return false;
        }

        if position == anywhere
            || position.path.len() > MAX_DEPTH
            || positions.len() >= MAX_POSITIONS
        {
            *positions = BTreeSet::from([anywhere]);
        } else {
            positions.insert(position);
        }

        true
    }

    fn retain(&mut self, mut keep: impl FnMut(&Position) -> bool) {
        self.0.retain(|_, positions| {
            positions.retain(&mut keep);
            !positions.is_empty()
        });
    }

    fn map(&self, mut f: impl FnMut(&Position) -> Option<Position>) -> Self {
        let mut contents = Self::default();

        for (&source, positions) in &self.0 {
            for position in positions.iter().filter_map(&mut f) {
                contents.insert(source, position);
            }
        }

        contents
    }

    /// The contents of a value that has this one at the path.
    fn at(&self, path: &[TypePath]) -> Self {
        self.map(|position| Some(position.at(path)))
    }

    /// The contents of the part of the value that's at the path.
    fn part(&self, path: &[TypePath]) -> Self {
        self.map(|position| position.part(path))
    }

    /// The contents of the value if it's the variant of an enum.
    fn in_variant(&self, variant: TypeId) -> Self {
        self.map(|position| {
            let mut position = position.clone();
            position.variants.push((0, variant));
            Some(position)
        })
    }

    /// The functions that the value can be, rather than have in it.
    fn called(&self) -> Vec<Source> {
        self.0
            .iter()
            .filter(|(_, positions)| positions.iter().any(|position| position.path.is_empty()))
            .map(|(&source, _)| source)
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

/// A check of what's at the path in a value.
fn check_at(check: Check, path: &[TypePath]) -> Check {
    path.iter().rev().fold(check, |check, step| match step {
        TypePath::First => Check::Pair(Box::new(check), Box::new(Check::None)),
        TypePath::Rest => Check::Pair(Box::new(Check::None), Box::new(check)),
    })
}

/// Whether the check looks at what's at the path in the value.
fn is_checked(check: &Check, path: &[TypePath]) -> bool {
    match check {
        Check::None | Check::Impossible => false,
        Check::And(checks) | Check::Or(checks) => {
            checks.iter().any(|check| is_checked(check, path))
        }
        Check::IsAtom { .. } | Check::IsPair { .. } | Check::Atom(_) => path.is_empty(),
        Check::Pair(first, rest) => match path.split_first() {
            None => true,
            Some((TypePath::First, path)) => is_checked(first, path),
            Some((TypePath::Rest, path)) => is_checked(rest, path),
        },
    }
}
