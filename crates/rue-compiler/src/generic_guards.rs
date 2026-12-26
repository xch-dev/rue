use std::collections::{HashMap, HashSet, VecDeque};
use std::ops::Range;

use indexmap::{IndexMap, IndexSet};
use rue_diagnostic::{DiagnosticKind, Note, SrcLoc};
use rue_types::{
    CheckError, Pair, Type, TypeId, function_values, resolve_refs, substitute_with_mappings,
    unwrap_semantic,
};

use crate::Compiler;

/// How many new types are made by following a call, which is when a generic is passed on as a part of
/// another type.
const MAX_NEW_TYPES: usize = 64;

/// How many times a type can be made a part of another one. A function that calls itself with a
/// larger type each time has no end of them.
const MAX_DEPTH: usize = 8;

/// How many calls are followed from each one. A function that calls itself with its generics in
/// another order can have as many instantiations as there are orders of them.
const MAX_FOLLOWED_CALLS: usize = 1024;

/// A type guard or `match` arm that checks a value of a type with generics in it at runtime.
#[derive(Debug, Clone)]
pub(crate) struct GenericGuard {
    pub srcloc: SrcLoc,
    pub from: TypeId,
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
}

impl Instantiation {
    /// Whether the location is in the arguments of the call, where a generic that it infers is only
    /// what this call instantiates it as, such as the type of `x` in
    /// `map(list, fn(x) => x is nil)`.
    fn binds(&self, generic: TypeId, srcloc: &SrcLoc) -> bool {
        self.inferred.contains(&generic)
            && self.srcloc.source.kind == srcloc.source.kind
            && self
                .args
                .as_ref()
                .is_some_and(|args| args.start <= srcloc.span.start && srcloc.span.end <= args.end)
    }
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
    /// The generics that lambdas have of their own.
    lambda_generics: IndexSet<TypeId>,
}

/// How much had been recorded (see [`GenericGuards::restore`]).
#[derive(Debug, Clone, Copy)]
pub(crate) struct GenericGuardsCheckpoint {
    guards: usize,
    instantiations: usize,
    partial_references: usize,
    lambda_generics: usize,
}

impl GenericGuards {
    pub fn checkpoint(&self) -> GenericGuardsCheckpoint {
        GenericGuardsCheckpoint {
            guards: self.guards.len(),
            instantiations: self.instantiations.len(),
            partial_references: self.partial_references.len(),
            lambda_generics: self.lambda_generics.len(),
        }
    }

    pub fn restore(&mut self, checkpoint: GenericGuardsCheckpoint) {
        self.guards.truncate(checkpoint.guards);
        self.instantiations.truncate(checkpoint.instantiations);
        self.partial_references
            .truncate(checkpoint.partial_references);
        self.lambda_generics.truncate(checkpoint.lambda_generics);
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

    pub fn add_lambda_generics(&mut self, generics: &[TypeId]) {
        self.lambda_generics.extend(generics);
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
    /// generic isn't a function itself in all of them. What uses it isn't checked or followed,
    /// since it isn't known what the generic is.
    Ambiguous,
}

impl Binding {
    fn includes(self, call: usize) -> bool {
        match self {
            Self::Any => true,
            Self::Call(binding) => binding == call,
            Self::Ambiguous => false,
        }
    }
}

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
    srcloc: &'a SrcLoc,
}

/// The guards and calls that use each generic.
#[derive(Default)]
struct Uses {
    guards: HashMap<TypeId, Vec<usize>>,
    calls: HashMap<TypeId, Vec<usize>>,
}

/// What a call makes the generics of the function that's called, which can be through the calls
/// that lead to it.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
struct Instantiated {
    call: usize,
    types: Vec<(TypeId, TypeId)>,
    /// The generics of the functions that led to the call, which the code of a lambda that's passed
    /// to the function that's called can use too.
    captured: Vec<(TypeId, TypeId)>,
}

impl Instantiated {
    fn get(&self, generic: TypeId) -> Option<TypeId> {
        find_type(&self.types, generic, |&(generic, _)| generic)
            .or_else(|| find_type(&self.captured, generic, |&(generic, _)| generic))
            .map(|&(_, ty)| ty)
    }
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
        let mut calls: Vec<(usize, bool)> = calls_by_generic
            .get(&generic)
            .into_iter()
            .flatten()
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

    let mut uses = Uses::default();
    let mut guard_uses = Vec::new();

    for (index, guard) in guards.iter().enumerate() {
        let generics = function_values(ctx.types_mut(), guard.from).generics;

        for &generic in &generics {
            uses.guards.entry(generic).or_default().push(index);
        }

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

        for &generic in &generics {
            uses.calls.entry(generic).or_default().push(call);
        }

        call_uses.push(CallUse {
            types,
            generics: generics
                .into_iter()
                .map(|generic| (generic, binding(generic, srcloc)))
                .collect(),
            srcloc,
        });
    }

    let captured = captured_generics(&guard_uses, &call_uses, &calls_by_generic);
    let mut pending: HashSet<TypeId> = lambda_generics.into_iter().collect();
    pending.retain(|generic| calls_by_generic.contains_key(generic));

    let mut checker = Checker {
        guards: guard_uses,
        calls: call_uses,
        uses,
        captured,
        pending,
        bound: HashMap::new(),
        has_function: HashMap::new(),
        substituted: HashMap::new(),
        checked: HashMap::new(),
    };

    for call in 0..instantiations.len() {
        if ctx.is_cancelled() {
            return;
        }

        checker.check_call(ctx, call);
    }
}

/// The generics that can be used together with ones of another function, in a lambda that's in the
/// function that they're declared by, so they're needed after that function calls another one.
fn captured_generics(
    guards: &[GuardUse<'_>],
    calls: &[CallUse<'_>],
    calls_by_generic: &HashMap<TypeId, Vec<(usize, bool)>>,
) -> HashSet<TypeId> {
    let mut captured = HashSet::new();
    let guards = guards.iter().map(|guard| guard.generics.clone());
    let uses = guards.chain(calls.iter().map(|call| {
        let generics = call.generics.iter();
        generics
            .map(|(&generic, &binding)| (generic, binding))
            .collect()
    }));

    for generics in uses {
        // Every call of the function that declares one of them declares the rest as well
        let is_declared_together = generics.first().is_none_or(|(first, _)| {
            let call = calls_by_generic.get(first).and_then(|calls| calls.first());

            generics.iter().all(|&(generic, binding)| {
                let declares = |&(call, _): &(usize, bool)| {
                    find_type(&calls[call].types, generic, |&(generic, ..)| generic).is_some()
                };
                binding == Binding::Any && call.is_none_or(declares)
            })
        });

        if is_declared_together {
            continue;
        }

        for (generic, binding) in generics {
            captured.insert(generic);

            if let Binding::Call(call) = binding {
                captured.extend(calls[call].generics.keys());
            }
        }
    }

    captured
}

/// What some of the generics are, in the order of the generics.
type Mappings = Vec<(TypeId, TypeId)>;

/// What each generic of a call is, in order, or [`None`] if it's not known.
type BoundTypes = Vec<(TypeId, Option<TypeId>)>;

struct Checker<'a> {
    guards: Vec<GuardUse<'a>>,
    calls: Vec<CallUse<'a>>,
    uses: Uses,
    /// See [`captured_generics`].
    captured: HashSet<TypeId>,
    /// The generics of lambdas that are called somewhere, which says what they are.
    pending: HashSet<TypeId>,
    /// What the generics that are bound by the calls that something is in the arguments of are, for
    /// the call that's being followed.
    bound: HashMap<usize, BoundTypes>,
    /// Whether each type that a generic was instantiated as has a function in it.
    has_function: HashMap<TypeId, bool>,
    /// The types that have been substituted, so that the same ones aren't made again for each call
    /// that leads to them.
    substituted: HashMap<(TypeId, Mappings), TypeId>,
    /// The guards that have been checked, and the types they're between if they check a function.
    checked: HashMap<(usize, Mappings), Option<(TypeId, TypeId)>>,
}

impl Checker<'_> {
    /// Reports the guards that check a function that the call instantiates generics as, in one
    /// error.
    fn check_call(&mut self, ctx: &mut Compiler, call: usize) {
        let types = self.calls[call].types.iter();
        let start = Instantiated {
            call,
            types: types.map(|&(generic, ty, _)| (generic, ty)).collect(),
            captured: Vec::new(),
        };

        let mut visited = HashSet::from([start.clone()]);
        let mut queue = VecDeque::from([(start, 0)]);
        let mut new_types = HashSet::new();
        let mut checked = None;
        let mut guards: IndexMap<_, SrcLoc> = IndexMap::new();

        while let Some((instantiated, depth)) = queue.pop_front() {
            let mut functions = Vec::new();
            self.bound.clear();

            for &(generic, ty) in &instantiated.types {
                if self.has_function(ctx, ty) {
                    functions.push(generic);
                }
            }

            for index in used_by(&self.uses.guards, &functions) {
                let srcloc = &self.guards[index].guard.srcloc;
                let span = &srcloc.span;
                let location = (srcloc.source.kind.clone(), span.start, span.end);

                if !guards.contains_key(&location)
                    && let Some(types) = self.check_guard(ctx, index, &instantiated, &functions)
                {
                    checked.get_or_insert(types);
                    guards.insert(location, self.guards[index].guard.srcloc.clone());
                }
            }

            for index in used_by(&self.uses.calls, &functions) {
                let allow_new_types = depth < MAX_DEPTH && new_types.len() < MAX_NEW_TYPES;

                let Some((next, types)) =
                    self.follow(ctx, index, &instantiated, &functions, allow_new_types)
                else {
                    continue;
                };

                if visited.len() < MAX_FOLLOWED_CALLS && visited.insert(next.clone()) {
                    queue.push_back((next, depth + usize::from(!types.is_empty())));
                    new_types.extend(types);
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

    fn has_function(&mut self, ctx: &mut Compiler, ty: TypeId) -> bool {
        *self
            .has_function
            .entry(ty)
            .or_insert_with(|| function_values(ctx.types_mut(), ty).has_function)
    }

    /// The types that the guard is between, if it checks a function when it's reached by the call.
    fn check_guard(
        &mut self,
        ctx: &mut Compiler,
        index: usize,
        instantiated: &Instantiated,
        functions: &[TypeId],
    ) -> Option<(TypeId, TypeId)> {
        let GuardUse { guard, generics } = &self.guards[index];

        if !generics.iter().any(|&(generic, binding)| {
            binding.includes(instantiated.call) && functions.contains(&generic)
        }) {
            return None;
        }

        let (from, to) = (guard.from, guard.to);
        let generics = generics.clone();
        let mappings = self.mappings(ctx, instantiated, generics)?;
        let key = (index, mappings);

        if let Some(&checked) = self.checked.get(&key) {
            return checked;
        }

        let from = self.substitute(ctx, from, &key.1);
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

    /// What another call makes its generics when it's reached by the call, if it passes a function
    /// on, and which of the types are new rather than passed on as they are. If new types aren't
    /// allowed, a call that needs one isn't followed.
    fn follow(
        &mut self,
        ctx: &mut Compiler,
        index: usize,
        instantiated: &Instantiated,
        functions: &[TypeId],
        allow_new_types: bool,
    ) -> Option<(Instantiated, Vec<TypeId>)> {
        let next = &self.calls[index];

        if !next.generics.iter().any(|(generic, binding)| {
            binding.includes(instantiated.call) && functions.contains(generic)
        }) {
            return None;
        }

        let types = next.types.clone();
        let generics = next.generics.clone();
        let mut next_types = Vec::with_capacity(types.len());
        let mut new_types = Vec::new();

        for (generic, ty, inner) in types {
            let inner = inner
                .iter()
                .map(|&inner| (inner, generics[&inner]))
                .collect();
            let mappings = self.mappings(ctx, instantiated, inner)?;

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

        let mut captured: Vec<_> = instantiated
            .types
            .iter()
            .chain(&instantiated.captured)
            .filter(|&&(generic, _)| {
                self.captured.contains(&generic)
                    && find_type(&next_types, generic, |&(generic, _)| generic).is_none()
            })
            .copied()
            .collect();
        captured.sort_by_key(|&(generic, _)| generic);
        captured.dedup_by_key(|&mut (generic, _)| generic);

        let next = Instantiated {
            call: index,
            types: next_types,
            captured,
        };

        Some((next, new_types))
    }

    /// What each of the generics is when it's reached by the call, leaving out the ones that nothing
    /// gives a type, or [`None`] if it's not known what one of them is.
    fn mappings(
        &mut self,
        ctx: &mut Compiler,
        instantiated: &Instantiated,
        generics: Vec<(TypeId, Binding)>,
    ) -> Option<Mappings> {
        let mut mappings = Vec::with_capacity(generics.len());

        for (generic, binding) in generics {
            let ty = match binding {
                Binding::Ambiguous => return None,
                Binding::Call(call) if call != instantiated.call => {
                    let types = self.bound_types(ctx, instantiated, call);
                    Some(find_type(types, generic, |&(generic, _)| generic)?.1?)
                }
                Binding::Any | Binding::Call(_) => {
                    let ty = instantiated.get(generic);

                    // The lambda that it's a generic of hasn't been called yet
                    if ty.is_none() && self.pending.contains(&generic) {
                        return None;
                    }

                    ty
                }
            };

            mappings.extend(ty.map(|ty| (generic, ty)));
        }

        mappings.sort_unstable();
        Some(mappings)
    }

    /// What the generics of another call are in its arguments, such as the type of the parameter of
    /// a lambda that's passed to a generic function. The types of that call can only have the
    /// generics of calls that it's in the arguments of in turn, so this ends.
    fn bound_types(
        &mut self,
        ctx: &mut Compiler,
        instantiated: &Instantiated,
        call: usize,
    ) -> &BoundTypes {
        if !self.bound.contains_key(&call) {
            let CallUse {
                types, generics, ..
            } = &self.calls[call];
            let generics = generics.clone();
            let mut bound = Vec::with_capacity(types.len());
            let mut mappings = HashMap::new();

            for (generic, ty, inner) in types.clone() {
                let inner = inner.iter().map(|&inner| (inner, generics[&inner]));
                let known = self.mappings(ctx, instantiated, inner.collect());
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

/// The indices of what uses any of the generics.
fn used_by(uses: &HashMap<TypeId, Vec<usize>>, generics: &[TypeId]) -> IndexSet<usize> {
    generics
        .iter()
        .filter_map(|generic| uses.get(generic))
        .flatten()
        .copied()
        .collect()
}
