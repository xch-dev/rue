//! Finds the functions whose value is inspected where it isn't the program they're built as.
//!
//! A function that's used as a value is the program it's compiled to on its own (see
//! [`crate::program_value`]), except for two kinds of references, since a program can't contain
//! itself:
//!
//! - A function that uses itself as a value, whether directly or through what it refers to, is
//!   the entrypoint of its own program, so it refers to itself through the environment.
//! - Functions that use each other as values are lowered as closures, wherever they're used.
//!
//! Calling one of those values does the same thing as calling the function, so passing a function
//! to another one that calls it is fine, as is returning it or putting it in a list. But its tree
//! hash isn't the hash of the program that's built, so this follows where the value of each
//! function can go, and reports the ones that reach something that depends on how the value is
//! represented: an operator such as `sha256tree`, or a type guard on a value whose type doesn't
//! say that it's a function, which is how the standard library's `tree_hash` goes through a value.
//!
//! What's in a pair, list or struct isn't told apart, other than by the types of its fields, and
//! neither are the calls to a function. So a function that reaches an operator isn't always
//! evaluated with that value, but one that's never reported doesn't reach any.

use std::collections::{HashMap, HashSet};

use indexmap::{IndexMap, IndexSet};
use rue_types::{TypeId, checks_opaque_value, may_contain_function};

use crate::{
    Database, FieldKind, Hir, HirId, Statement, Symbol, SymbolId, UnaryOp,
    program_value::is_candidate, reachable_body, reachable_statements,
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
    /// The reference and what it reaches are both parts of the function's own program.
    Recursive,
    /// The function doesn't have a program that can be used as a value, since it and the other
    /// function use each other as values.
    Cyclic(SymbolId),
}

/// Finds the exposed references in the roots and everything they refer to, in the order that
/// they're found. The program constants must have been added first (see
/// [`Database::add_program_constants`]).
pub fn find_exposed_programs(
    db: &mut Database,
    roots: impl IntoIterator<Item = SymbolId>,
) -> Vec<ExposedProgram> {
    let mut flow = Flow::new(db);
    flow.pending.extend(roots);
    let mut next = 0;

    while let Some(&owner) = flow.pending.get_index(next) {
        flow.visit_owner(owner);
        next += 1;
    }

    flow.solve();
    flow.exposed_programs()
}

/// A function that's the value of an expression, along with the reference to it that is.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
struct FunctionValue {
    function: SymbolId,
    reference: HirId,
    /// The function, or the constant, whose code the reference is in.
    owner: SymbolId,
}

/// Somewhere that a value can be.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
enum Place {
    /// The value of a parameter, binding or constant.
    Symbol(SymbolId),
    /// What a function returns.
    Return(SymbolId),
    /// The result of a call to a function that's a value.
    Call(HirId),
}

/// What the value of an expression can be, or have in it.
#[derive(Debug, Default, Clone)]
struct Contents {
    functions: Vec<FunctionValue>,
    places: Vec<Place>,
}

impl Contents {
    fn place(place: Place) -> Self {
        Self {
            functions: Vec::new(),
            places: vec![place],
        }
    }

    fn extend(&mut self, other: Self) {
        self.functions.extend(other.functions);
        self.places.extend(other.places);
    }

    fn is_empty(&self) -> bool {
        self.functions.is_empty() && self.places.is_empty()
    }
}

/// The arguments of a call to a function that's a value.
#[derive(Debug, Clone)]
struct ValueCall {
    result: Place,
    arguments: Vec<Contents>,
    spread: bool,
}

struct Flow<'a> {
    db: &'a mut Database,
    /// The functions and constants that are referred to, in the order they were found.
    pending: IndexSet<SymbolId>,
    /// The function or constant whose code is being visited.
    owner: Option<SymbolId>,
    bindings: HashSet<SymbolId>,
    /// The functions and constants that each function or constant refers to.
    references: HashMap<SymbolId, Vec<SymbolId>>,
    /// Every reference to a function as a value, in the order they were found.
    function_values: IndexSet<FunctionValue>,
    /// The function values that can be in each place.
    values: HashMap<Place, IndexSet<FunctionValue>>,
    /// The places that the values in each place also go to.
    edges: HashMap<Place, IndexSet<Place>>,
    /// The calls to the values in each place.
    calls: HashMap<Place, Vec<ValueCall>>,
    /// The values that have been added to a place, but haven't gone any further.
    queue: Vec<(Place, FunctionValue)>,
    /// What's inspected, along with the function or constant whose code does.
    inspected: Vec<(SymbolId, Contents)>,
    may_contain_function: HashMap<TypeId, bool>,
}

impl<'a> Flow<'a> {
    fn new(db: &'a mut Database) -> Self {
        Self {
            db,
            pending: IndexSet::new(),
            owner: None,
            bindings: HashSet::new(),
            references: HashMap::new(),
            function_values: IndexSet::new(),
            values: HashMap::new(),
            edges: HashMap::new(),
            calls: HashMap::new(),
            queue: Vec::new(),
            inspected: Vec::new(),
            may_contain_function: HashMap::new(),
        }
    }

    fn owner(&self) -> SymbolId {
        self.owner.expect("only the code of an owner is visited")
    }

    fn visit_owner(&mut self, owner: SymbolId) {
        self.owner = Some(owner);

        let (hir, place) = match self.db.symbol(owner) {
            Symbol::Function(function) => (function.body, Place::Return(owner)),
            Symbol::Constant(constant) => (constant.value.hir, Place::Symbol(owner)),
            _ => unreachable!("only functions and constants are owners"),
        };

        let contents = self.visit(hir);
        self.connect(contents, place);
    }

    fn visit_binding(&mut self, symbol: SymbolId) {
        if !self.bindings.insert(symbol) {
            return;
        }

        let Symbol::Binding(binding) = self.db.symbol(symbol) else {
            return;
        };
        let value = binding.value.clone();
        let contents = self.visit(value.hir);

        // The type of a field that's bound by a pattern is only recorded in its binding
        if self.is_field(value.hir) && !self.may_contain_function(value.ty) {
            return;
        }

        self.connect(contents, Place::Symbol(symbol));
    }

    fn refer_to(&mut self, symbol: SymbolId) {
        self.pending.insert(symbol);
        self.references
            .entry(self.owner())
            .or_default()
            .push(symbol);
    }

    fn visit(&mut self, hir: HirId) -> Contents {
        rue_types::grow_stack(|| self.visit_inner(hir))
    }

    fn visit_inner(&mut self, hir: HirId) -> Contents {
        match self.db.hir(hir).clone() {
            Hir::Reference(symbol) => match self.db.symbol(symbol) {
                Symbol::Function(_) => self.function_value(symbol, hir),
                Symbol::Constant(_) => {
                    self.refer_to(symbol);
                    Contents::place(Place::Symbol(symbol))
                }
                Symbol::Binding(_) => {
                    self.visit_binding(symbol);
                    Contents::place(Place::Symbol(symbol))
                }
                Symbol::Parameter(_) => Contents::place(Place::Symbol(symbol)),
                Symbol::Unresolved | Symbol::Module(_) | Symbol::Builtin(_) => Contents::default(),
            },
            Hir::Lambda(function) | Hir::Program(function) => self.function_value(function, hir),
            Hir::Cast(value) => self.visit(value),
            Hir::If(condition, then, else_, _) => {
                self.visit(condition);
                let mut contents = self.visit(then);
                contents.extend(self.visit(else_));
                contents
            }
            // The program that's built is a release build, so this is only what one lowers, the
            // same as for the functions that are used as values
            Hir::Block(block) => {
                for statement in reachable_statements(&block.statements) {
                    if let Statement::Let(symbol, _) = statement {
                        self.visit_binding(*symbol);
                    }

                    for hir in statement.lowered_hirs(false) {
                        let contents = self.visit(hir);

                        if matches!(statement, Statement::Return(..)) {
                            self.connect(contents, Place::Return(self.owner()));
                        }
                    }
                }

                reachable_body(&block.statements, block.body)
                    .map(|body| self.visit(body))
                    .unwrap_or_default()
            }
            Hir::FunctionCall(call) => {
                let arguments = call.args.iter().map(|&arg| self.visit(arg)).collect();
                let spread = !call.nil_terminated;

                if let Hir::Reference(symbol) = *self.db.hir(self.db.without_casts(call.function))
                    && matches!(self.db.symbol(symbol), Symbol::Function(_))
                {
                    self.refer_to(symbol);
                    self.pass_arguments(symbol, arguments, spread);
                    return Contents::place(Place::Return(symbol));
                }

                let result = Place::Call(hir);
                let function = self.visit(call.function);
                let call = ValueCall {
                    result,
                    arguments,
                    spread,
                };

                for value in function.functions {
                    self.call_value(value.function, &call);
                }

                for place in function.places {
                    self.calls.entry(place).or_default().push(call.clone());
                }

                Contents::place(result)
            }
            // One that couldn't be evaluated has already been reported, which it is if it depends
            // on the program that it's in
            Hir::Const(expr) => {
                if expr.result.is_some() {
                    self.visit(expr.value)
                } else {
                    Contents::default()
                }
            }
            Hir::Guard(guard) => {
                let contents = self.visit(guard.value);

                if !contents.is_empty()
                    && self.db.hir_type(guard.value).is_none_or(|ty| {
                        checks_opaque_value(self.db.types_mut(), ty, &guard.runtime_check())
                    })
                {
                    self.inspected.push((self.owner(), contents));
                }

                Contents::default()
            }
            Hir::FieldAccess(access) if matches!(access.kind, FieldKind::Path(_)) => {
                let contents = self.visit(access.value);
                self.typed(hir, contents)
            }
            Hir::Unary(UnaryOp::First | UnaryOp::Rest, value) => {
                let contents = self.visit(value);
                self.typed(hir, contents)
            }
            node @ (Hir::Pair(..) | Hir::List(_) | Hir::Struct(_)) => {
                let mut contents = Contents::default();

                for child in node.children() {
                    contents.extend(self.visit(child));
                }

                contents
            }
            // Everything else depends on its operands, and evaluates to an atom, or to something
            // that's made of them
            node => {
                for child in node.children() {
                    let contents = self.visit(child);

                    if !contents.is_empty() {
                        self.inspected.push((self.owner(), contents));
                    }
                }

                Contents::default()
            }
        }
    }

    /// The contents of a part of a value, unless its type says that there isn't a function in it.
    fn typed(&mut self, hir: HirId, contents: Contents) -> Contents {
        match self.db.hir_type(hir) {
            Some(ty) if !contents.is_empty() && !self.may_contain_function(ty) => {
                Contents::default()
            }
            _ => contents,
        }
    }

    fn may_contain_function(&mut self, ty: TypeId) -> bool {
        if let Some(&result) = self.may_contain_function.get(&ty) {
            return result;
        }

        let result = may_contain_function(self.db.types_mut(), ty);
        self.may_contain_function.insert(ty, result);
        result
    }

    fn is_field(&self, hir: HirId) -> bool {
        matches!(
            self.db.hir(hir),
            Hir::FieldAccess(_) | Hir::Unary(UnaryOp::First | UnaryOp::Rest, _)
        )
    }

    fn function_value(&mut self, function: SymbolId, reference: HirId) -> Contents {
        self.refer_to(function);

        let value = FunctionValue {
            function,
            reference,
            owner: self.owner(),
        };
        self.function_values.insert(value);

        Contents {
            functions: vec![value],
            places: Vec::new(),
        }
    }

    /// Adds the contents to what can be in the place.
    fn connect(&mut self, contents: Contents, place: Place) {
        for value in contents.functions {
            self.add_value(place, value);
        }

        for source in contents.places {
            if self.edges.entry(source).or_default().insert(place) {
                let values: Vec<FunctionValue> = self
                    .values
                    .get(&source)
                    .into_iter()
                    .flatten()
                    .copied()
                    .collect();

                for value in values {
                    self.add_value(place, value);
                }
            }
        }
    }

    fn add_value(&mut self, place: Place, value: FunctionValue) {
        if self.values.entry(place).or_default().insert(value) {
            self.queue.push((place, value));
        }
    }

    fn call_value(&mut self, function: SymbolId, call: &ValueCall) {
        self.pass_arguments(function, call.arguments.clone(), call.spread);
        self.connect(Contents::place(Place::Return(function)), call.result);
    }

    fn pass_arguments(&mut self, function: SymbolId, arguments: Vec<Contents>, spread: bool) {
        let Symbol::Function(function) = self.db.symbol(function) else {
            return;
        };
        let function = function.clone();
        let last = arguments.len().saturating_sub(1);

        for (index, contents) in arguments.into_iter().enumerate() {
            // The items of an argument that's spread can be for any of the parameters left
            let parameters: Vec<SymbolId> = if spread && index == last {
                function.parameters.iter().skip(index).copied().collect()
            } else {
                function.argument_parameter(index).into_iter().collect()
            };

            for parameter in parameters {
                self.connect(contents.clone(), Place::Symbol(parameter));
            }
        }
    }

    /// Follows every value to all of the places it can go.
    fn solve(&mut self) {
        while let Some((place, value)) = self.queue.pop() {
            let targets: Vec<Place> = self
                .edges
                .get(&place)
                .into_iter()
                .flatten()
                .copied()
                .collect();

            for target in targets {
                self.add_value(target, value);
            }

            for call in self.calls.get(&place).cloned().unwrap_or_default() {
                self.call_value(value.function, &call);
            }
        }
    }

    fn exposed_programs(&self) -> Vec<ExposedProgram> {
        // The functions and constants whose code inspects each function value
        let mut inspected: IndexMap<FunctionValue, Vec<SymbolId>> = IndexMap::new();

        for (owner, contents) in &self.inspected {
            let values = contents
                .places
                .iter()
                .filter_map(|place| self.values.get(place))
                .flatten()
                .chain(&contents.functions);

            for &value in values {
                if is_candidate(self.db, value.function) {
                    inspected.entry(value).or_default().push(*owner);
                }
            }
        }

        let mut reachable = HashMap::new();
        let mut recursive = HashSet::new();
        let mut results = Vec::new();

        let exposed: Vec<(FunctionValue, Vec<SymbolId>)> = self
            .function_values
            .iter()
            .filter_map(|value| Some((*value, inspected.swap_remove(value)?)))
            .collect();

        for (value, inspectors) in &exposed {
            let program = reachable
                .entry(value.function)
                .or_insert_with(|| self.reachable_from(value.function));

            if program.contains(&value.owner)
                && inspectors.iter().any(|owner| program.contains(owner))
            {
                recursive.insert(value.function);
                results.push(ExposedProgram {
                    function: value.function,
                    reference: value.reference,
                    kind: ExposedProgramKind::Recursive,
                });
            }
        }

        // The other references to a function that's been reported are fixed along with that one
        for (value, _) in &exposed {
            if !recursive.contains(&value.function)
                && self.db.program_constant(value.function).is_none()
                && let Some(other) = self.mutual_value(value.function)
            {
                results.push(ExposedProgram {
                    function: value.function,
                    reference: value.reference,
                    kind: ExposedProgramKind::Cyclic(other),
                });
            }
        }

        results
    }

    /// The function and everything its program is made of, following both calls and values.
    fn reachable_from(&self, function: SymbolId) -> HashSet<SymbolId> {
        let mut reachable = HashSet::new();
        let mut stack = vec![function];

        while let Some(symbol) = stack.pop() {
            if reachable.insert(symbol) {
                stack.extend(self.references.get(&symbol).into_iter().flatten());
            }
        }

        reachable
    }

    /// Another function that the function uses as a value, and that uses it as a value.
    fn mutual_value(&self, function: SymbolId) -> Option<SymbolId> {
        let values_of = |function| {
            let reachable = self.reachable_from(function);

            self.function_values
                .iter()
                .filter(|value| reachable.contains(&value.owner))
                .map(|value| value.function)
                .filter(|&function| is_candidate(self.db, function))
                .collect::<IndexSet<_>>()
        };

        values_of(function)
            .into_iter()
            .find(|&other| other != function && values_of(other).contains(&function))
    }
}
