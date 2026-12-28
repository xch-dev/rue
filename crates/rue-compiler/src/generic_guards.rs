use std::collections::{HashMap, HashSet, VecDeque};
use std::iter;
use std::ops::Range;

use indexmap::{IndexMap, IndexSet};
use rue_diagnostic::{DiagnosticKind, Note, SrcLoc};
use rue_types::{
    CheckError, Pair, Type, TypeId, function_values, resolve_refs, step, substitute_with_mappings,
    unwrap_semantic,
};

use crate::Compiler;

/// How many new types are made by following a call, which is when a generic is passed on as a part of
/// another type.
const MAX_NEW_TYPES: usize = 64;

/// How many times a type can be made a part of another one. A function that calls itself with a
/// larger type each time has no end of them.
const MAX_DEPTH: usize = 8;

/// How many instantiations of the same function are followed from each call. A function that calls
/// itself with its generics in another order can have as many as there are orders of them.
const MAX_INSTANTIATIONS: usize = 64;

/// How many types can be made by all of this in the whole program. Every call can lead to as many
/// checks as the other limits allow, and the types that they make are kept, so many calls of a few
/// recursive functions would use gigabytes. The largest examples only make a few thousand.
const MAX_TOTAL_TYPES: usize = 500_000;

/// A type guard or `match` arm that checks a value of a type with generics in it at runtime.
#[derive(Debug, Clone)]
pub(crate) struct GenericGuard {
    pub srcloc: SrcLoc,
    pub from: TypeId,
    pub to: TypeId,
}

/// What's left of a type with generics in it once a guard or `match` arm fails.
#[derive(Debug, Clone, Copy)]
pub(crate) struct Remaining {
    pub from: TypeId,
    /// The type that was subtracted from it.
    pub to: TypeId,
}

/// What the generics of a function are where it's called, or where it's referenced with generic
/// arguments.
#[derive(Debug, Clone)]
pub(crate) struct Instantiation {
    pub srcloc: SrcLoc,
    pub generics: HashMap<TypeId, TypeId>,
    /// Where the arguments are, if it's a call that has any.
    pub args: Option<Range<usize>>,
    /// The generics that the call infers, which can be in the types of its arguments until it has.
    /// The others are ones it's given, and the ones as they're declared if it infers copies of
    /// them, which are only in the arguments if they're the generics of another call that it's in
    /// the arguments of, or of the function that it's in.
    pub inferred: Vec<TypeId>,
    /// If the function calls itself, the generics that the call changes. A lambda's parameter can
    /// have the function's own generic as its type in place of the one that the call infers, so
    /// it's not known which of them the generic is in the lambdas.
    pub changed: Vec<TypeId>,
    /// The lambdas in the arguments, if the call changes any of the function's own generics.
    pub lambdas: Vec<Range<usize>>,
}

impl Instantiation {
    /// A function that's referenced with all of its generic arguments.
    pub fn reference(srcloc: SrcLoc, generics: HashMap<TypeId, TypeId>) -> Self {
        Self {
            srcloc,
            generics,
            args: None,
            inferred: Vec::new(),
            changed: Vec::new(),
            lambdas: Vec::new(),
        }
    }

    /// Whether the location is in the arguments of the call, where a generic that it infers is only
    /// what this call instantiates it as, such as the type of `x` in
    /// `map(list, fn(x) => x is nil)`.
    fn binds(&self, generic: TypeId, srcloc: &SrcLoc) -> bool {
        self.inferred.contains(&generic)
            && self.srcloc.source.kind == srcloc.source.kind
            && self
                .args
                .as_ref()
                .is_some_and(|args| contains(args, &srcloc.span))
    }

    /// Whether it's not known if the generic is the one of this call or of the function it's in.
    fn is_ambiguous(&self, generic: TypeId, srcloc: &SrcLoc) -> bool {
        self.changed.contains(&generic)
            && self.srcloc.source.kind == srcloc.source.kind
            && self
                .lambdas
                .iter()
                .any(|lambda| contains(lambda, &srcloc.span))
    }
}

fn contains(outer: &Range<usize>, inner: &Range<usize>) -> bool {
    outer.start <= inner.start && inner.end <= outer.end
}

/// The generic arguments of a function that's referenced with a `_` for some of them, which a call
/// of it infers.
#[derive(Debug, Clone)]
pub(crate) struct PartialReference {
    pub given: HashMap<TypeId, TypeId>,
    /// The generics that are left to be inferred, in order.
    pub omitted: Vec<TypeId>,
}

/// The guards on generics, and what the generics are instantiated as, which are compared once
/// everything has been compiled (see [`check_generic_guards`]).
#[derive(Debug, Default, Clone)]
pub(crate) struct GenericGuards {
    guards: Vec<GenericGuard>,
    instantiations: Vec<Instantiation>,
    /// The references that leave some of the generics out, by the type of the function that they
    /// result in.
    partial_references: IndexMap<TypeId, PartialReference>,
    /// The generics that lambdas have of their own, and where each lambda is.
    lambda_generics: IndexMap<TypeId, SrcLoc>,
    /// How each type that's left once a guard fails was worked out.
    remaining: IndexMap<TypeId, Remaining>,
}

/// How much had been recorded (see [`GenericGuards::restore`]).
#[derive(Debug, Clone, Copy)]
pub(crate) struct GenericGuardsCheckpoint {
    guards: usize,
    instantiations: usize,
    partial_references: usize,
    lambda_generics: usize,
    remaining: usize,
}

impl GenericGuards {
    pub fn checkpoint(&self) -> GenericGuardsCheckpoint {
        GenericGuardsCheckpoint {
            guards: self.guards.len(),
            instantiations: self.instantiations.len(),
            partial_references: self.partial_references.len(),
            lambda_generics: self.lambda_generics.len(),
            remaining: self.remaining.len(),
        }
    }

    pub fn restore(&mut self, checkpoint: GenericGuardsCheckpoint) {
        self.guards.truncate(checkpoint.guards);
        self.instantiations.truncate(checkpoint.instantiations);
        self.partial_references
            .truncate(checkpoint.partial_references);
        self.lambda_generics.truncate(checkpoint.lambda_generics);
        self.remaining.truncate(checkpoint.remaining);
    }

    pub fn push_guard(&mut self, guard: GenericGuard) {
        self.guards.push(guard);
    }

    pub fn push_instantiation(&mut self, instantiation: Instantiation) {
        self.instantiations.push(instantiation);
    }

    pub fn add_partial_reference(&mut self, ty: TypeId, reference: PartialReference) {
        self.partial_references.insert(ty, reference);
    }

    pub fn add_lambda_generics(&mut self, generics: &[TypeId], srcloc: &SrcLoc) {
        self.lambda_generics
            .extend(generics.iter().map(|&generic| (generic, srcloc.clone())));
    }

    pub fn add_remaining(&mut self, ty: TypeId, remaining: Remaining) {
        self.remaining.insert(ty, remaining);
    }

    /// How the type was worked out, if it's what's left of another one.
    pub fn remaining(&self, ty: TypeId) -> Option<Remaining> {
        self.remaining.get(&ty).copied()
    }

    /// How the type and each of the ones before it was worked out, from the last to the first.
    fn steps(&self, mut ty: TypeId) -> impl Iterator<Item = Remaining> {
        iter::from_fn(move || {
            let remaining = self.remaining(ty)?;
            ty = remaining.from;
            Some(remaining)
        })
    }

    /// If both types are what's left of the same one, the types that were only subtracted to get to
    /// the second one, in order.
    pub fn subtracted_since(&self, first: TypeId, second: TypeId) -> Option<Vec<TypeId>> {
        if self.steps(first).last()?.from != self.steps(second).last()?.from {
            return None;
        }

        let before: HashSet<TypeId> = self.steps(first).map(|step| step.to).collect();
        let mut subtracted: Vec<_> = self
            .steps(second)
            .map(|step| step.to)
            .filter(|to| !before.contains(to))
            .collect();

        subtracted.reverse();
        Some(subtracted)
    }

    pub fn partial_reference(&self, ty: TypeId) -> Option<&PartialReference> {
        self.partial_references.get(&ty)
    }
}

/// Which calls say what a generic is where it's used.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Binding {
    /// Any call of the function that the generic is declared by, since the use is in its body.
    Any,
    /// Only this one, since the use is in its arguments.
    Call(usize),
    /// The use is in the arguments of a call that's in the arguments of another call of the same
    /// function. They share their generics, so it's not known which of them the use is of, and the
    /// generic isn't a function itself in all of them. The same goes for a lambda that's passed to
    /// a call of the function that it's in (see [`Instantiation::changed`]). What uses it isn't
    /// checked or followed, since it isn't known what the generic is.
    Ambiguous,
}

/// A generic, and the call that says what it is, or [`None`] if it's any call of the function that
/// it's declared by.
type BoundGeneric = (TypeId, Option<usize>);

/// A guard on a type with generics in it, and which calls say what each of them is.
struct GuardUse<'a> {
    guard: &'a GenericGuard,
    generics: Vec<(TypeId, Binding)>,
}

/// A call, and which calls say what the generics are in the types that it instantiates its own as.
struct CallUse<'a> {
    /// Each generic of the function that's called and what it's instantiated as, in order, with the
    /// generics in that type.
    types: Vec<(TypeId, TypeId, Vec<TypeId>)>,
    /// All of the generics in the types.
    generics: HashMap<TypeId, Binding>,
    /// Whether it's a call of a lambda with generics of its own.
    is_lambda: bool,
    srcloc: &'a SrcLoc,
}

/// The guards and calls that depend on what each generic is.
#[derive(Default)]
struct Uses {
    guards: HashMap<BoundGeneric, IndexSet<usize>>,
    calls: HashMap<BoundGeneric, IndexSet<usize>>,
}

/// What some of the generics are, in the order of the generics.
type Mappings = Vec<(TypeId, TypeId)>;

/// What each generic of a call is, in order, or [`None`] if it's not known.
type BoundTypes = Vec<(TypeId, Option<TypeId>)>;

/// What a call makes the generics of the function that's called, which can be through the calls
/// that lead to it. For a lambda, the generics of the code that it's in are included.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
struct Instantiated {
    /// The first generic that the function declares, which says which one it is. Calls of it that
    /// make its generics the same lead to the same guards.
    function: TypeId,
    types: Mappings,
}

/// Reports the calls that instantiate a generic as a function, if a type guard checks the function
/// at runtime. That's an error where the guard is on a function type, since how a function is
/// represented differs between debug and release builds (see [`CheckError::FunctionType`]), but a
/// guard on a generic is compiled without knowing whether it's one.
///
/// Each call that gives a generic a type with a function in it is followed on its own, to the calls
/// that instantiate their generics as types with that generic in them, and so on. All of a call's
/// generics are followed together, since what one of them is can mean that a guard never gets to a
/// function in another.
///
/// What's in a function is checked for each call of the function that's followed, including the
/// lambdas in it. The parameter of a lambda can have the type of a generic of the function that the
/// lambda is passed to, which is what the call that it's in the arguments of makes it.
///
/// A generic function that's called through a value whose type is written out, such as
/// `fn<T>(value: T) -> Bool`, isn't followed, since the type has generics of its own. Neither is
/// one that's passed as a value with `_` for some of its generic arguments, or a value whose type
/// was narrowed to one with `Any` in it, such as by `value is (Any, Any)`, since it's not a generic
/// anymore, and a guard on `Any` can check a function without an error.
pub(crate) fn check_generic_guards(ctx: &mut Compiler) {
    let GenericGuards {
        guards,
        instantiations,
        lambda_generics,
        remaining,
        ..
    } = ctx.generic_guards().clone();

    if guards.is_empty() {
        return;
    }

    let mut calls_by_generic: HashMap<TypeId, Vec<(usize, bool)>> = HashMap::new();
    let mut call_types = Vec::new();

    for (call, instantiation) in instantiations.iter().enumerate() {
        let mut generics: Vec<_> = instantiation.generics.iter().collect();
        generics.sort_unstable();

        let mut types = Vec::new();

        for (&generic, &ty) in generics {
            let inner = function_values(ctx.types_mut(), ty).generics;
            types.push((generic, ty, inner));

            let ty = unwrap_semantic(ctx.types_mut(), ty, true);
            let is_function = matches!(ctx.ty(ty), Type::Function(_));

            calls_by_generic
                .entry(generic)
                .or_default()
                .push((call, is_function));
        }

        call_types.push(types);
    }

    let binding = |generic: TypeId, srcloc: &SrcLoc| {
        let calls = calls_by_generic.get(&generic).into_iter().flatten();

        if calls
            .clone()
            .any(|&(call, _)| instantiations[call].is_ambiguous(generic, srcloc))
        {
            return Binding::Ambiguous;
        }

        let mut calls: Vec<(usize, bool)> = calls
            .copied()
            .filter(|&(call, _)| instantiations[call].binds(generic, srcloc))
            .collect();

        // The innermost call is the one with the shortest arguments
        calls.sort_by_key(|&(call, _)| instantiations[call].args.as_ref().map(Range::len));

        match calls.as_slice() {
            [] => Binding::Any,
            [(call, _), others @ ..] if others.iter().all(|&(_, is_function)| is_function) => {
                Binding::Call(*call)
            }
            _ => Binding::Ambiguous,
        }
    };

    let mut guard_uses = Vec::new();

    for guard in &guards {
        let generics = generics_of(ctx, &remaining, guard.from);

        guard_uses.push(GuardUse {
            guard,
            generics: generics
                .into_iter()
                .map(|generic| (generic, binding(generic, &guard.srcloc)))
                .collect(),
        });
    }

    let mut call_uses = Vec::new();

    for (call, types) in call_types.into_iter().enumerate() {
        let srcloc = &instantiations[call].srcloc;
        let generics: IndexSet<TypeId> = types
            .iter()
            .flat_map(|(_, _, inner)| inner)
            .copied()
            .collect();

        call_uses.push(CallUse {
            is_lambda: types
                .iter()
                .any(|(generic, ..)| lambda_generics.contains_key(generic)),
            types,
            generics: generics
                .into_iter()
                .map(|generic| (generic, binding(generic, srcloc)))
                .collect(),
            srcloc,
        });
    }

    let call_dependencies: Vec<_> = call_uses
        .iter()
        .map(|call| {
            let generics = call.generics.iter();
            dependencies(&call_uses, generics.map(|(&generic, &ty)| (generic, ty)))
        })
        .collect();

    let mut uses = Uses::default();

    for (index, guard) in guard_uses.iter().enumerate() {
        let generics = dependencies(&call_uses, guard.generics.iter().copied());

        for &generic in &generics {
            uses.guards.entry(generic).or_default().insert(index);
        }

        uses.add_lambda_calls(&call_uses, &call_dependencies, &calls_by_generic, &generics);
    }

    for (index, generics) in call_dependencies.iter().enumerate() {
        for &generic in generics {
            uses.calls.entry(generic).or_default().insert(index);
        }

        uses.add_lambda_calls(&call_uses, &call_dependencies, &calls_by_generic, generics);
    }

    let mut checker = Checker {
        guards: guard_uses,
        calls: call_uses,
        uses,
        called_lambdas: lambda_generics
            .iter()
            .filter(|(generic, _)| calls_by_generic.contains_key(*generic))
            .map(|(&generic, srcloc)| (generic, srcloc))
            .collect(),
        bound: HashMap::new(),
        has_function: HashMap::new(),
        substituted: HashMap::new(),
        left: HashMap::new(),
        checked: HashMap::new(),
        remaining,
        max_types: ctx.types_mut().len() + MAX_TOTAL_TYPES,
    };

    for call in 0..instantiations.len() {
        if ctx.is_cancelled() {
            return;
        }

        checker.check_call(ctx, call);
    }
}

/// The generics that a type depends on, which includes any that were removed by the guards that it's
/// left from.
fn generics_of(
    ctx: &mut Compiler,
    remaining: &IndexMap<TypeId, Remaining>,
    mut ty: TypeId,
) -> Vec<TypeId> {
    while let Some(&Remaining { from, .. }) = remaining.get(&ty) {
        ty = from;
    }

    function_values(ctx.types_mut(), ty).generics
}

/// All of the generics that something depends on, which includes the ones in the types that the
/// calls it's in the arguments of make their generics. There are none if it's not known which call
/// one of them is from, since what uses it can't be checked.
fn dependencies(
    calls: &[CallUse<'_>],
    generics: impl Iterator<Item = (TypeId, Binding)>,
) -> IndexSet<BoundGeneric> {
    let mut dependencies = IndexSet::new();
    let mut pending: Vec<_> = generics.collect();

    while let Some((generic, binding)) = pending.pop() {
        let call = match binding {
            Binding::Any => None,
            Binding::Call(call) => Some(call),
            Binding::Ambiguous => return IndexSet::new(),
        };

        if !dependencies.insert((generic, call)) {
            continue;
        }

        if let Some(CallUse {
            types, generics, ..
        }) = call.map(|call| &calls[call])
            && let Some((_, _, inner)) = find_type(types, generic, |&(generic, ..)| generic)
        {
            pending.extend(inner.iter().map(|&inner| (inner, generics[&inner])));
        }
    }

    dependencies
}

impl Uses {
    /// What's in a lambda with generics of its own is only checked once the lambda is called, so
    /// the calls of it depend on the other generics that are used in it. If it's in another lambda,
    /// so do the calls of that one.
    fn add_lambda_calls(
        &mut self,
        calls: &[CallUse<'_>],
        call_dependencies: &[IndexSet<BoundGeneric>],
        calls_by_generic: &HashMap<TypeId, Vec<(usize, bool)>>,
        generics: &IndexSet<BoundGeneric>,
    ) {
        let mut reached = generics.clone();
        let mut next = 0;

        while let Some(&(generic, call)) = reached.get_index(next) {
            next += 1;

            if call.is_some() {
                continue;
            }

            for &(call, _) in calls_by_generic.get(&generic).into_iter().flatten() {
                let CallUse {
                    types, is_lambda, ..
                } = &calls[call];

                if !is_lambda {
                    break;
                }

                reached.extend(&call_dependencies[call]);

                for &other in generics {
                    if find_type(types, other.0, |&(generic, ..)| generic).is_none() {
                        self.calls.entry(other).or_default().insert(call);
                    }
                }
            }
        }
    }
}

struct Checker<'a> {
    guards: Vec<GuardUse<'a>>,
    calls: Vec<CallUse<'a>>,
    uses: Uses,
    /// The generics of lambdas that are called somewhere, and where the lambdas are.
    called_lambdas: HashMap<TypeId, &'a SrcLoc>,
    /// What the generics of the calls that something is in the arguments of are, for the code
    /// that's being checked.
    bound: HashMap<usize, BoundTypes>,
    /// Whether each type that a generic was instantiated as has a function in it.
    has_function: HashMap<TypeId, bool>,
    /// The types that have been substituted, so that the same ones aren't made again for each call
    /// that leads to them.
    substituted: HashMap<(TypeId, Mappings), TypeId>,
    /// What the guards before really leave of the types that were substituted (see
    /// [`Self::remaining`]).
    left: HashMap<(TypeId, Mappings), TypeId>,
    /// The guards that have been checked, and the types they're between if they check a function.
    checked: HashMap<(usize, Mappings), Option<(TypeId, TypeId)>>,
    /// How each type that's left once a guard fails was worked out.
    remaining: IndexMap<TypeId, Remaining>,
    /// How many types there can be before nothing else is followed or checked.
    max_types: usize,
}

/// The code that guards are being checked in.
#[derive(Clone, Copy)]
struct Code<'a> {
    /// The call that's being checked, which leads to the code.
    start: usize,
    /// What the generics that are declared by the functions that the code is in are.
    types: &'a Mappings,
}

impl Checker<'_> {
    /// Reports the guards that check a function that the call instantiates generics as, in one
    /// error.
    fn check_call(&mut self, ctx: &mut Compiler, call: usize) {
        let types = self.calls[call].types.iter();
        let types = types.map(|&(generic, ty, _)| (generic, ty)).collect();
        let functions = self.functions(ctx, &types);

        if functions.is_empty() {
            return;
        }

        // The generics of the function that the call is in aren't known, but the types of the
        // parameters of a lambda that it's in are
        let code = Code {
            start: call,
            types: &Mappings::new(),
        };
        self.bound.clear();

        let Some((start, _)) = self.follow(ctx, call, code, true) else {
            return;
        };

        // The code in the arguments of the call is in the same function as the call
        let in_arguments = functions.iter().map(|&generic| (generic, Some(call)));
        let mut queue = VecDeque::from([(Mappings::new(), in_arguments.collect::<Vec<_>>(), 0)]);
        queue.push_back((
            start.types.clone(),
            self.used_generics(ctx, call, &start),
            0,
        ));

        let mut visited = HashSet::from([start]);
        let mut new_types = HashSet::new();
        let mut instantiations: HashMap<TypeId, usize> = HashMap::new();
        let mut checked = None;
        let mut guards: IndexMap<_, SrcLoc> = IndexMap::new();

        while let Some((types, generics, depth)) = queue.pop_front() {
            let code = Code {
                start: call,
                types: &types,
            };
            self.bound.clear();

            for index in used_by(&self.uses.guards, &generics) {
                let srcloc = &self.guards[index].guard.srcloc;
                let span = &srcloc.span;
                let location = (srcloc.source.kind.clone(), span.start, span.end);

                if !guards.contains_key(&location)
                    && let Some(types) = self.check_guard(ctx, index, code)
                {
                    checked.get_or_insert(types);
                    guards.insert(location, self.guards[index].guard.srcloc.clone());
                }
            }

            for index in used_by(&self.uses.calls, &generics) {
                let allow_new_types = depth < MAX_DEPTH && new_types.len() < MAX_NEW_TYPES;

                let Some((next, types)) = self.follow(ctx, index, code, allow_new_types) else {
                    continue;
                };

                let count = instantiations.entry(next.function).or_default();

                if *count < MAX_INSTANTIATIONS
                    && ctx.types_mut().len() < self.max_types
                    && !visited.contains(&next)
                {
                    *count += 1;
                    let generics = self.used_generics(ctx, index, &next);
                    let depth = depth + usize::from(!types.is_empty());
                    queue.push_back((next.types.clone(), generics, depth));
                    new_types.extend(types);
                    visited.insert(next);
                }
            }
        }

        if let Some((from, to)) = checked {
            let kind =
                DiagnosticKind::GenericFunctionTypeCheck(ctx.type_name(from), ctx.type_name(to));

            ctx.diagnostic_at(self.calls[call].srcloc.clone(), kind)
                .notes
                .extend(
                    guards
                        .into_values()
                        .map(|srcloc| Note::at(srcloc, "The value is checked here")),
                );
        }
    }

    /// The generics that are types with a function in them.
    fn functions(&mut self, ctx: &mut Compiler, types: &Mappings) -> Vec<TypeId> {
        types
            .iter()
            .filter(|&&(_, ty)| self.has_function(ctx, ty))
            .map(|&(generic, _)| generic)
            .collect()
    }

    /// The generics that decide what to check in the function that's called, which are the ones that
    /// are functions. In a lambda, any of its own can be used with a function from outside of it.
    fn used_generics(
        &mut self,
        ctx: &mut Compiler,
        call: usize,
        instantiated: &Instantiated,
    ) -> Vec<BoundGeneric> {
        let call = &self.calls[call];

        let generics = if call.is_lambda {
            call.types.iter().map(|&(generic, ..)| generic).collect()
        } else {
            self.functions(ctx, &instantiated.types)
        };

        generics
            .into_iter()
            .map(|generic| (generic, None))
            .collect()
    }

    fn has_function(&mut self, ctx: &mut Compiler, ty: TypeId) -> bool {
        *self
            .has_function
            .entry(ty)
            .or_insert_with(|| function_values(ctx.types_mut(), ty).has_function)
    }

    /// The types that the guard is between, if it checks a function in the code.
    fn check_guard(
        &mut self,
        ctx: &mut Compiler,
        index: usize,
        code: Code<'_>,
    ) -> Option<(TypeId, TypeId)> {
        let GuardUse { guard, generics } = &self.guards[index];
        let (from, to) = (guard.from, guard.to);
        let generics = generics.clone();
        let mappings = self.mappings(ctx, code, generics)?;
        let key = (index, mappings);

        if let Some(&checked) = self.checked.get(&key) {
            return checked;
        }

        if ctx.types_mut().len() >= self.max_types {
            return None;
        }

        let from = self.remaining(ctx, from, &key.1);
        let to = self.substitute(ctx, to, &key.1);
        let builtins = ctx.builtins().types;

        let checked = matches!(
            rue_types::check(ctx.types_mut(), &builtins, from, to),
            Err(CheckError::FunctionType)
        )
        .then_some((from, to));

        self.checked.insert(key, checked);
        checked
    }

    /// What's left of a type once the guards before it have failed, with what its generics are.
    ///
    /// That's worked out again rather than substituted, since a guard that only covers some of the
    /// values while the generics aren't known can cover all of them once they are, and then the
    /// ones after it never check anything.
    fn remaining(&mut self, ctx: &mut Compiler, ty: TypeId, mappings: &Mappings) -> TypeId {
        if mappings.is_empty() {
            return ty;
        }

        let mut steps = Vec::new();
        let mut from = ty;

        while let Some(&remaining) = self.remaining.get(&from)
            && !self.left.contains_key(&(from, mappings.clone()))
        {
            steps.push((from, remaining.to));
            from = remaining.from;
        }

        let mut left = match self.left.get(&(from, mappings.clone())) {
            Some(&left) => left,
            None => self.substitute(ctx, from, mappings),
        };

        for (ty, to) in steps.into_iter().rev() {
            let to = self.substitute(ctx, to, mappings);
            let builtins = ctx.builtins().types;
            left = rue_types::subtract(ctx.types_mut(), &builtins, left, to);
            self.left.insert((ty, mappings.clone()), left);
        }

        left
    }

    /// What another call makes its generics in the code, and which of the types are new rather than
    /// passed on as they are. If new types aren't allowed, a call that needs one isn't followed.
    fn follow(
        &mut self,
        ctx: &mut Compiler,
        index: usize,
        code: Code<'_>,
        allow_new_types: bool,
    ) -> Option<(Instantiated, Vec<TypeId>)> {
        step();

        let next = &self.calls[index];
        let is_lambda = next.is_lambda;
        let types = next.types.clone();
        let generics = next.generics.clone();
        let mut next_types = Vec::with_capacity(types.len());
        let mut new_types = Vec::new();

        for (generic, ty, inner) in types {
            let inner = inner
                .iter()
                .map(|&inner| (inner, generics[&inner]))
                .collect();
            let mappings = self.mappings(ctx, code, inner)?;

            // A generic that's passed on as it is stays the same type, so that calls which only do
            // that are followed once
            let own = resolve_refs(ctx.types_mut(), ty);

            let ty = if mappings.is_empty() {
                ty
            } else if let &[(inner, ty)] = mappings.as_slice()
                && inner == own
            {
                ty
            } else if allow_new_types {
                let ty = self.substitute(ctx, ty, &mappings);
                new_types.push(ty);
                ty
            } else {
                return None;
            };

            next_types.push((generic, ty));
        }

        let function = next_types.first()?.0;

        if is_lambda {
            let outer = code.types.iter().filter(|&&(generic, _)| {
                find_type(&next_types, generic, |&(generic, _)| generic).is_none()
            });
            let outer: Vec<_> = outer.copied().collect();
            next_types.extend(outer);
            next_types.sort_unstable();
        }

        let next = Instantiated {
            function,
            types: next_types,
        };

        Some((next, new_types))
    }

    /// What each of the generics is in the code, leaving out the ones that nothing gives a type, or
    /// [`None`] if it's not known what one of them is.
    fn mappings(
        &mut self,
        ctx: &mut Compiler,
        code: Code<'_>,
        generics: Vec<(TypeId, Binding)>,
    ) -> Option<Mappings> {
        let mut mappings = Vec::with_capacity(generics.len());

        for (generic, binding) in generics {
            let ty = match binding {
                Binding::Ambiguous => return None,
                Binding::Call(call) => {
                    let types = self.bound_types(ctx, code, call);
                    find_type(types, generic, |&(generic, _)| generic)?.1?
                }
                Binding::Any => match find_type(code.types, generic, |&(generic, _)| generic) {
                    Some(&(_, ty)) => ty,
                    None if self.is_called_later(generic, code.start) => return None,
                    None => continue,
                },
            };

            mappings.push((generic, ty));
        }

        mappings.sort_unstable();
        Some(mappings)
    }

    /// Whether the generic is one of a lambda that's called to say what it is, unless the call
    /// that's being checked is in the lambda itself, where it could be anything.
    fn is_called_later(&self, generic: TypeId, start: usize) -> bool {
        let start = self.calls[start].srcloc;

        self.called_lambdas.get(&generic).is_some_and(|lambda| {
            lambda.source.kind != start.source.kind || !contains(&lambda.span, &start.span)
        })
    }

    /// What the generics of another call are in its arguments, such as the type of the parameter of
    /// a lambda that's passed to a generic function. The types of that call can only have the
    /// generics of calls that it's in the arguments of in turn, so this ends.
    fn bound_types(&mut self, ctx: &mut Compiler, code: Code<'_>, call: usize) -> &BoundTypes {
        if !self.bound.contains_key(&call) {
            let CallUse {
                types, generics, ..
            } = &self.calls[call];
            let generics = generics.clone();
            let mut bound = Vec::with_capacity(types.len());
            let mut mappings = HashMap::new();

            for (generic, ty, inner) in types.clone() {
                let inner = inner.iter().map(|&inner| (inner, generics[&inner]));
                let known = self.mappings(ctx, code, inner.collect());
                bound.push((generic, known.is_some().then_some(ty)));
                mappings.extend(known.unwrap_or_default());
            }

            // They're substituted together, as the parts of one type, so that they share the types
            // in them. Otherwise, types that are each made of all of the ones that are bound by
            // the call outside of this one would double in size for each call.
            let end = ctx.alloc_type(Type::Never);
            let types = bound.iter().rev().filter_map(|&(_, ty)| ty);
            let all = types.fold(end, |rest, ty| {
                ctx.alloc_type(Type::Pair(Pair::new(ty, rest)))
            });
            let mut rest = substitute_with_mappings(ctx.types_mut(), all, &mappings);

            for ty in bound.iter_mut().filter_map(|(_, ty)| ty.as_mut()) {
                if let Type::Pair(pair) = *ctx.ty(rest) {
                    (*ty, rest) = (pair.first, pair.rest);
                }
            }

            self.bound.insert(call, bound);
        }

        &self.bound[&call]
    }

    fn substitute(&mut self, ctx: &mut Compiler, ty: TypeId, mappings: &Mappings) -> TypeId {
        if mappings.is_empty() {
            return ty;
        }

        *self
            .substituted
            .entry((ty, mappings.clone()))
            .or_insert_with(|| {
                let mappings = mappings.iter().copied().collect();
                substitute_with_mappings(ctx.types_mut(), ty, &mappings)
            })
    }
}

/// Finds a generic in a list that's in the order of the generics.
fn find_type<T>(types: &[T], generic: TypeId, key: impl Fn(&T) -> TypeId) -> Option<&T> {
    let index = types.binary_search_by_key(&generic, key).ok()?;
    Some(&types[index])
}

/// The indices of what depends on any of the generics.
fn used_by(
    uses: &HashMap<BoundGeneric, IndexSet<usize>>,
    generics: &[BoundGeneric],
) -> IndexSet<usize> {
    generics
        .iter()
        .filter_map(|generic| uses.get(generic))
        .flatten()
        .copied()
        .collect()
}
