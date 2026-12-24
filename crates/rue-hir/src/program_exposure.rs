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
//! What's outside of the code that's compiled can inspect a value too: an external function that's
//! loaded from a file, or a function that's one of the program's own arguments. Passing one of the
//! values to those is reported as well, unless the parameter's type says that it's a function, which
//! they're expected to only call.
//!
//! The same code can be in more than one program, where a function's value is something else, so
//! what's in a function's own program is followed separately (see [`Context`]). Every call to a
//! function in the same program is followed together, and a value that's nested too deeply (which
//! recursion can do) is only told apart from what's next to it by its type.

use std::collections::{HashMap, HashSet};

use indexmap::{IndexMap, IndexSet};
use rue_types::{
    Check, TypeId, TypePath, checks_opaque_value, contains_opaque_value, extract_functions,
    is_function_at, may_contain_function,
};

use crate::{
    Database, FieldAccess, FieldKind, FunctionCall, FunctionKind, Hir, HirId, ParameterSymbol,
    Statement, Symbol, SymbolId, UnaryOp,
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
/// they refer to, in the order that they're found. The program constants must have been added
/// first (see [`Database::add_program_constants`]).
pub fn find_exposed_programs(
    db: &mut Database,
    roots: impl IntoIterator<Item = SymbolId>,
) -> Vec<ExposedProgram> {
    let mut flow = Flow::new(db);

    for root in roots {
        flow.pending.insert((None, root));

        if flow.uses_itself(root) {
            flow.pending.insert((Some(root), root));
        }
    }

    let mut next = 0;

    while let Some(&code) = flow.pending.get_index(next) {
        flow.visit_code(code);
        next += 1;
    }

    flow.solve();
    flow.inspect_unknown_calls();
    flow.exposed_programs()
}

/// The program that code is in: the function's own if there is one, for a function that uses itself
/// as a value, and otherwise any other program.
type Context = Option<SymbolId>;

/// A function or constant whose code is in a program.
type Code = (Context, SymbolId);

/// How many places in a value the same function can be before they aren't told apart anymore.
const MAX_POSITIONS: usize = 16;

/// How deep in a value a function can be before it isn't told apart from what's next to it.
const MAX_DEPTH: usize = 32;

/// A function that's a value, along with the reference to it that is.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
struct FunctionValue {
    function: SymbolId,
    reference: HirId,
    context: Context,
}

/// Where something is in a value, as the path to it.
#[derive(Debug, Default, Clone, PartialEq, Eq, Hash)]
struct Position {
    path: Vec<TypePath>,
    /// Whether it could be anywhere in what's at the path, rather than being all of it.
    within: bool,
}

/// Somewhere that a value can be.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
enum Place {
    /// The value of a parameter, binding or constant.
    Symbol(Context, SymbolId),
    /// What a function returns.
    Return(Context, SymbolId),
    /// The result of a call to a function that's a value.
    Call(Context, HirId),
}

/// The part of the value in a place that's at the path.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
struct Part {
    place: Place,
    path: Vec<TypePath>,
    /// Whether the type of the part says that there isn't a function in it, which is only relied
    /// on if it isn't known where the function is, since a cast that isn't checked can be wrong.
    without_functions: bool,
}

#[derive(Debug, Clone)]
enum Source {
    Function(FunctionValue),
    Part(Part),
}

/// Something in the value of an expression, and the path to it.
#[derive(Debug, Clone)]
struct Item {
    path: Vec<TypePath>,
    source: Source,
}

/// Everything that can be in the value of an expression.
type Contents = Vec<Item>;

/// Where a part of the value in a place also goes, which is to the path in the value in the target.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
struct Edge {
    part: Vec<TypePath>,
    without_functions: bool,
    path: Vec<TypePath>,
    target: Place,
}

/// A call to a function that's a value.
#[derive(Debug, Clone)]
struct ValueCall {
    result: Place,
    /// The type of the function.
    ty: Option<TypeId>,
    arguments: Vec<Contents>,
    nil_terminated: bool,
}

/// Something that depends on how a value is represented.
#[derive(Debug)]
struct Inspection {
    contents: Contents,
    kind: InspectionKind,
}

#[derive(Debug)]
enum InspectionKind {
    /// Depends on all of the value.
    All,
    /// A type guard, with the type of the value and what's checked.
    Guard(Option<TypeId>, Check),
    /// Passed as a parameter of the type to code that isn't known, which can inspect anything that
    /// the type doesn't say is a function.
    Unknown(TypeId),
}

struct Flow<'a> {
    db: &'a mut Database,
    /// The code that's referred to, in the order it was found.
    pending: IndexSet<Code>,
    /// Whether each function uses itself as a value.
    uses_itself: HashMap<SymbolId, bool>,
    bindings: HashSet<(Context, SymbolId)>,
    /// Every reference to a function as a value, in the order they were found.
    references: IndexSet<HirId>,
    values: HashMap<Place, IndexMap<FunctionValue, IndexSet<Position>>>,
    edges: HashMap<Place, IndexSet<Edge>>,
    /// The calls to what's in the parts of each place.
    calls: HashMap<Place, Vec<(Part, ValueCall)>>,
    /// The results of the calls that a function reaches.
    known_calls: HashSet<Place>,
    /// The values that have been added to a place, but haven't gone any further.
    queue: Vec<(Place, Position, FunctionValue)>,
    inspections: Vec<Inspection>,
}

impl<'a> Flow<'a> {
    fn new(db: &'a mut Database) -> Self {
        Self {
            db,
            pending: IndexSet::new(),
            uses_itself: HashMap::new(),
            bindings: HashSet::new(),
            references: IndexSet::new(),
            values: HashMap::new(),
            edges: HashMap::new(),
            calls: HashMap::new(),
            known_calls: HashSet::new(),
            queue: Vec::new(),
            inspections: Vec::new(),
        }
    }

    fn uses_itself(&mut self, function: SymbolId) -> bool {
        let db = &*self.db;
        *self.uses_itself.entry(function).or_insert_with(|| {
            is_candidate(db, function) && find_value_references(db, function).contains(&function)
        })
    }

    /// Whether the function's value is the program that the function is built as.
    fn is_own_program(&self, value: FunctionValue) -> bool {
        value.context != Some(value.function) && self.db.program_constant(value.function).is_some()
    }

    /// The code that a call to the value evaluates.
    fn code_of(&mut self, value: FunctionValue) -> Code {
        let context = if self.is_own_program(value) {
            self.uses_itself(value.function).then_some(value.function)
        } else {
            value.context
        };

        (context, value.function)
    }

    fn visit_code(&mut self, code: Code) {
        let (context, symbol) = code;

        let (hir, target) = match self.db.symbol(symbol) {
            Symbol::Function(function) if function.kind == FunctionKind::External => {
                for parameter in function.parameters.clone() {
                    if let Symbol::Parameter(ParameterSymbol { ty, .. }) =
                        *self.db.symbol(parameter)
                    {
                        let contents = in_place(Place::Symbol(context, parameter));
                        self.inspect(contents, InspectionKind::Unknown(ty));
                    }
                }

                return;
            }
            Symbol::Function(function) => (function.body, Place::Return(context, symbol)),
            Symbol::Constant(constant) => (constant.value.hir, Place::Symbol(context, symbol)),
            _ => return,
        };

        let contents = self.visit(code, hir);
        self.connect(contents, &[], target);
    }

    fn visit_binding(&mut self, code: Code, symbol: SymbolId) {
        if !self.bindings.insert((code.0, symbol)) {
            return;
        }

        let Symbol::Binding(binding) = self.db.symbol(symbol) else {
            return;
        };
        let value = binding.value.clone();
        let mut contents = self.visit(code, value.hir);

        // The type of a field that's bound by a pattern is only recorded in its binding
        if is_part(self.db.hir(value.hir)) {
            self.apply_type(&mut contents, Some(value.ty));
        }

        self.connect(contents, &[], Place::Symbol(code.0, symbol));
    }

    fn visit(&mut self, code: Code, hir: HirId) -> Contents {
        rue_types::grow_stack(|| self.visit_inner(code, hir))
    }

    fn visit_inner(&mut self, code: Code, hir: HirId) -> Contents {
        match self.db.hir(hir).clone() {
            Hir::Reference(symbol) => match self.db.symbol(symbol) {
                Symbol::Function(_) => self.function_value(code, symbol, hir),
                // A constant that's declared can't depend on the program it's in, since it would
                // depend on itself, which is reported where it's declared. The default value of a
                // field is a constant without a name, which can.
                Symbol::Constant(constant) => {
                    let context = code.0.filter(|_| constant.name.is_none());
                    self.pending.insert((context, symbol));
                    in_place(Place::Symbol(context, symbol))
                }
                Symbol::Binding(_) => {
                    self.visit_binding(code, symbol);
                    in_place(Place::Symbol(code.0, symbol))
                }
                Symbol::Parameter(_) => in_place(Place::Symbol(code.0, symbol)),
                Symbol::Unresolved | Symbol::Module(_) | Symbol::Builtin(_) => Contents::new(),
            },
            Hir::Lambda(function) | Hir::Program(function) => {
                self.function_value(code, function, hir)
            }
            Hir::Cast(value) => self.visit(code, value),
            Hir::If(condition, then, else_, _) => {
                self.visit(code, condition);
                let mut contents = self.visit(code, then);
                contents.extend(self.visit(code, else_));
                contents
            }
            // The program that's built is a release build, so this is only what one lowers, the
            // same as for the functions that are used as values
            Hir::Block(block) => {
                for statement in reachable_statements(&block.statements) {
                    if let Statement::Let(symbol, _) = statement {
                        self.visit_binding(code, *symbol);
                    }

                    for hir in statement.lowered_hirs(false) {
                        let contents = self.visit(code, hir);

                        if matches!(statement, Statement::Return(..)) {
                            self.connect(contents, &[], Place::Return(code.0, code.1));
                        }
                    }
                }

                reachable_body(&block.statements, block.body)
                    .map(|body| self.visit(code, body))
                    .unwrap_or_default()
            }
            Hir::FunctionCall(call) => self.visit_call(code, hir, &call),
            // It's evaluated as a program of its own, and only what it evaluates to is in this one
            Hir::Const(expr) => self.visit((None, code.1), expr.value),
            Hir::Guard(guard) => {
                let contents = self.visit(code, guard.value);
                let ty = self.db.hir_type(guard.value);
                self.inspect(contents, InspectionKind::Guard(ty, guard.runtime_check()));
                Contents::new()
            }
            Hir::FieldAccess(FieldAccess {
                value,
                kind: FieldKind::Path(path),
                ..
            }) => self.visit_part(code, hir, value, &path),
            Hir::Unary(UnaryOp::First, value) => {
                self.visit_part(code, hir, value, &[TypePath::First])
            }
            Hir::Unary(UnaryOp::Rest, value) => {
                self.visit_part(code, hir, value, &[TypePath::Rest])
            }
            Hir::Pair(first, rest) => {
                let mut contents = Contents::new();
                self.visit_at(code, first, &[TypePath::First], &mut contents);
                self.visit_at(code, rest, &[TypePath::Rest], &mut contents);
                contents
            }
            Hir::List(list) => {
                let mut contents = Contents::new();

                for (index, &item) in list.items.iter().enumerate() {
                    let is_tail = !list.nil_terminated && index + 1 == list.items.len();
                    self.visit_at(code, item, &item_path(index, is_tail), &mut contents);
                }

                contents
            }
            Hir::Struct(initializer) => {
                let shape = initializer.shape();
                let mut contents = Contents::new();

                for (index, value) in initializer.values().enumerate() {
                    let path = shape.path(index).expect("every value is in the shape");
                    self.visit_at(code, value, &path, &mut contents);
                }

                contents
            }
            // Everything else depends on its operands, and evaluates to an atom, or to something
            // that's made of them
            node => {
                for child in node.children() {
                    let contents = self.visit(code, child);
                    self.inspect(contents, InspectionKind::All);
                }

                Contents::new()
            }
        }
    }

    fn visit_at(&mut self, code: Code, hir: HirId, path: &[TypePath], contents: &mut Contents) {
        for mut item in self.visit(code, hir) {
            item.path.splice(0..0, path.iter().copied());
            contents.push(item);
        }
    }

    /// The contents of the part of the value that's at the path.
    fn visit_part(&mut self, code: Code, hir: HirId, value: HirId, path: &[TypePath]) -> Contents {
        let mut contents = part_of(self.visit(code, value), path);
        let ty = self.db.hir_type(hir);
        self.apply_type(&mut contents, ty);
        contents
    }

    fn apply_type(&mut self, contents: &mut Contents, ty: Option<TypeId>) {
        if contents.is_empty() || ty.is_none_or(|ty| may_contain_function(self.db.types_mut(), ty))
        {
            return;
        }

        for item in contents {
            if let Source::Part(part) = &mut item.source {
                part.without_functions = true;
            }
        }
    }

    fn visit_call(&mut self, code: Code, hir: HirId, call: &FunctionCall) -> Contents {
        let arguments: Vec<Contents> = call.args.iter().map(|&arg| self.visit(code, arg)).collect();

        if let Hir::Reference(symbol) = *self.db.hir(self.db.without_casts(call.function))
            && matches!(self.db.symbol(symbol), Symbol::Function(_))
        {
            let callee = (code.0, symbol);
            self.pending.insert(callee);
            self.pass_arguments(callee, &arguments, call.nil_terminated);
            return in_place(Place::Return(code.0, symbol));
        }

        let result = Place::Call(code.0, hir);
        let value_call = ValueCall {
            result,
            ty: self.db.hir_type(call.function),
            arguments,
            nil_terminated: call.nil_terminated,
        };

        for item in self.visit(code, call.function) {
            match item.source {
                Source::Function(value) => self.call_value(value, &value_call),
                Source::Part(part) => self
                    .calls
                    .entry(part.place)
                    .or_default()
                    .push((part, value_call.clone())),
            }
        }

        in_place(result)
    }

    fn inspect(&mut self, contents: Contents, kind: InspectionKind) {
        if !contents.is_empty() {
            self.inspections.push(Inspection { contents, kind });
        }
    }

    fn function_value(&mut self, code: Code, function: SymbolId, reference: HirId) -> Contents {
        let value = FunctionValue {
            function,
            reference,
            context: code.0,
        };

        self.references.insert(reference);
        let code = self.code_of(value);
        self.pending.insert(code);

        vec![Item {
            path: Vec::new(),
            source: Source::Function(value),
        }]
    }

    /// Adds the contents to what can be at the path in the target.
    fn connect(&mut self, contents: Contents, path: &[TypePath], target: Place) {
        for item in contents {
            let path = [path, &item.path].concat();

            match item.source {
                Source::Function(value) => {
                    let position = Position {
                        path,
                        within: false,
                    };
                    self.add_value(target, position, value);
                }
                Source::Part(part) => {
                    let edge = Edge {
                        part: part.path,
                        without_functions: part.without_functions,
                        path,
                        target,
                    };

                    if self
                        .edges
                        .entry(part.place)
                        .or_default()
                        .insert(edge.clone())
                    {
                        for (position, value) in self.values_in(part.place) {
                            self.follow(&edge, &position, value);
                        }
                    }
                }
            }
        }
    }

    fn values_in(&self, place: Place) -> Vec<(Position, FunctionValue)> {
        self.values
            .get(&place)
            .into_iter()
            .flatten()
            .flat_map(|(value, positions)| {
                positions.iter().map(|position| (position.clone(), *value))
            })
            .collect()
    }

    fn follow(&mut self, edge: &Edge, position: &Position, value: FunctionValue) {
        if let Some(mut position) = position.part(&edge.part, edge.without_functions) {
            position.path.splice(0..0, edge.path.iter().copied());
            self.add_value(edge.target, position, value);
        }
    }

    fn add_value(&mut self, place: Place, mut position: Position, value: FunctionValue) {
        let anywhere = Position {
            path: Vec::new(),
            within: true,
        };
        let positions = self
            .values
            .entry(place)
            .or_default()
            .entry(value)
            .or_default();

        if positions.contains(&anywhere) {
            return;
        }

        if position.path.len() > MAX_DEPTH || positions.len() >= MAX_POSITIONS {
            position = anywhere;
            positions.clear();
        }

        if positions.insert(position.clone()) {
            self.queue.push((place, position, value));
        }
    }

    fn call_value(&mut self, value: FunctionValue, call: &ValueCall) {
        self.known_calls.insert(call.result);
        let code = self.code_of(value);
        self.pass_arguments(code, &call.arguments, call.nil_terminated);
        self.connect(in_place(Place::Return(code.0, code.1)), &[], call.result);
    }

    fn pass_arguments(&mut self, code: Code, arguments: &[Contents], nil_terminated: bool) {
        let Symbol::Function(function) = self.db.symbol(code.1) else {
            return;
        };
        let parameters = function.parameters.clone();
        let nil_terminated_parameters = function.nil_terminated;

        for (index, path, contents) in passed_as(
            arguments,
            nil_terminated,
            parameters.len(),
            nil_terminated_parameters,
        ) {
            self.connect(contents, &path, Place::Symbol(code.0, parameters[index]));
        }
    }

    /// Adds the arguments of the calls that no function reaches, which are to functions that are
    /// arguments of the program itself, to what's inspected.
    fn inspect_unknown_calls(&mut self) {
        let calls: IndexMap<Place, ValueCall> = std::mem::take(&mut self.calls)
            .into_values()
            .flatten()
            .map(|(_, call)| (call.result, call))
            .filter(|(result, _)| !self.known_calls.contains(result))
            .collect();

        for call in calls.into_values() {
            let functions = call
                .ty
                .map(|ty| extract_functions(self.db.types_mut(), ty, true))
                .unwrap_or_default();
            let [function] = functions.as_slice() else {
                continue;
            };

            for (index, path, mut contents) in passed_as(
                &call.arguments,
                call.nil_terminated,
                function.params.len(),
                function.nil_terminated,
            ) {
                for item in &mut contents {
                    item.path.splice(0..0, path.iter().copied());
                }

                self.inspect(contents, InspectionKind::Unknown(function.params[index].ty));
            }
        }
    }

    /// Follows every value to all of the places it can go.
    fn solve(&mut self) {
        while let Some((place, position, value)) = self.queue.pop() {
            let edges: Vec<Edge> = self
                .edges
                .get(&place)
                .into_iter()
                .flatten()
                .cloned()
                .collect();

            for edge in edges {
                self.follow(&edge, &position, value);
            }

            let calls: Vec<ValueCall> = self
                .calls
                .get(&place)
                .into_iter()
                .flatten()
                .filter(|(part, _)| {
                    position
                        .part(&part.path, part.without_functions)
                        .is_some_and(|position| position.path.is_empty())
                })
                .map(|(_, call)| call.clone())
                .collect();

            for call in calls {
                self.call_value(value, &call);
            }
        }
    }

    fn exposed_programs(&mut self) -> Vec<ExposedProgram> {
        let mut exposed: IndexMap<HirId, FunctionValue> = IndexMap::new();

        for inspection in std::mem::take(&mut self.inspections) {
            for value in self.inspected_values(&inspection) {
                if !is_candidate(self.db, value.function) || self.is_own_program(value) {
                    continue;
                }

                // The same reference can be in the function's own program and others
                let is_recursive = value.context == Some(value.function);
                let entry = exposed.entry(value.reference).or_insert(value);

                if is_recursive {
                    *entry = value;
                }
            }
        }

        let recursive: HashSet<SymbolId> = exposed
            .values()
            .filter(|value| value.context == Some(value.function))
            .map(|value| value.function)
            .collect();

        self.references
            .iter()
            .filter_map(|reference| {
                let value = exposed.get(reference)?;

                let kind = if value.context == Some(value.function) {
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

    fn inspected_values(&mut self, inspection: &Inspection) -> HashSet<FunctionValue> {
        // A function that could be anywhere in the value is only checked where the type of the
        // value doesn't say that it's a function, since that would be an error
        let types = self.db.types_mut();
        let checks_anywhere = match &inspection.kind {
            InspectionKind::Guard(Some(ty), check) => checks_opaque_value(types, *ty, check),
            InspectionKind::Unknown(ty) => contains_opaque_value(types, *ty),
            InspectionKind::Guard(None, _) | InspectionKind::All => true,
        };

        let mut inspected = HashSet::new();

        for item in &inspection.contents {
            let values: Vec<_> = match &item.source {
                Source::Function(value) => vec![(Position::default(), *value)],
                Source::Part(part) => self
                    .values
                    .get(&part.place)
                    .into_iter()
                    .flatten()
                    .flat_map(|(value, positions)| {
                        positions.iter().map(move |position| (position, value))
                    })
                    .filter_map(|(position, value)| {
                        let position = position.part(&part.path, part.without_functions)?;
                        Some((position, *value))
                    })
                    .collect(),
            };

            for (mut position, value) in values {
                position.path.splice(0..0, item.path.iter().copied());

                let is_inspected = match &inspection.kind {
                    _ if position.within => checks_anywhere,
                    InspectionKind::Guard(_, check) => is_checked(check, &position.path),
                    InspectionKind::Unknown(ty) => {
                        !is_function_at(self.db.types_mut(), *ty, &position.path)
                    }
                    InspectionKind::All => true,
                };

                if is_inspected {
                    inspected.insert(value);
                }
            }
        }

        inspected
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

impl Position {
    /// Where the same thing is in the part of the value that's at the path, if it's in it.
    fn part(&self, path: &[TypePath], without_functions: bool) -> Option<Self> {
        if self.within && without_functions {
            return None;
        }

        // A part of the function itself can only be read if its type is wrong, so it's treated as
        // the function
        let path = match self.path.strip_prefix(path) {
            Some(rest) => rest.to_vec(),
            None if path.starts_with(&self.path) => Vec::new(),
            None => return None,
        };

        Some(Self {
            path,
            within: self.within,
        })
    }
}

fn in_place(place: Place) -> Contents {
    vec![Item {
        path: Vec::new(),
        source: Source::Part(Part {
            place,
            path: Vec::new(),
            without_functions: false,
        }),
    }]
}

/// The part of the contents that's at the path.
fn part_of(contents: Contents, path: &[TypePath]) -> Contents {
    contents
        .into_iter()
        .filter_map(|mut item| {
            if item.path.starts_with(path) {
                item.path.drain(..path.len());
            } else {
                let inner = path.strip_prefix(item.path.as_slice())?;

                if let Source::Part(part) = &mut item.source {
                    part.path.extend(inner);
                }

                item.path.clear();
            }

            Some(item)
        })
        .collect()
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
                passed.push((parameter, Vec::new(), part_of(contents.clone(), &path)));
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
