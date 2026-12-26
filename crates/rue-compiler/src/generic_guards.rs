use std::collections::{HashMap, HashSet, VecDeque};
use std::ops::Range;

use indexmap::{IndexMap, IndexSet};
use rue_diagnostic::{DiagnosticKind, Note, SrcLoc};
use rue_types::{
    CheckError, Type, TypeId, function_values, resolve_refs, substitute_with_mappings,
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
    /// The generics that are also the ones of the function that the call is in, since it calls
    /// itself. In the arguments, they're that function's own.
    pub recursive: Vec<TypeId>,
}

impl Instantiation {
    /// Whether the location is in the arguments of the call, where a generic of the function that's
    /// called is only what this call instantiates it as, such as the type of `x` in
    /// `map(list, fn(x) => x is nil)`.
    fn binds(&self, generic: TypeId, srcloc: &SrcLoc) -> bool {
        self.generics.contains_key(&generic)
            && !self.recursive.contains(&generic)
            && self.srcloc.source.kind == srcloc.source.kind
            && self
                .args
                .as_ref()
                .is_some_and(|args| args.start <= srcloc.span.start && srcloc.span.end <= args.end)
    }
}

/// The guards on generics, and what the generics are instantiated as, which are compared once
/// everything has been compiled (see [`check_generic_guards`]).
#[derive(Debug, Default, Clone)]
pub(crate) struct GenericGuards {
    guards: Vec<GenericGuard>,
    instantiations: Vec<Instantiation>,
}

impl GenericGuards {
    pub fn checkpoint(&self) -> (usize, usize) {
        (self.guards.len(), self.instantiations.len())
    }

    pub fn restore(&mut self, (guards, instantiations): (usize, usize)) {
        self.guards.truncate(guards);
        self.instantiations.truncate(instantiations);
    }

    pub fn push_guard(&mut self, guard: GenericGuard) {
        self.guards.push(guard);
    }

    pub fn push_instantiation(&mut self, instantiation: Instantiation) {
        self.instantiations.push(instantiation);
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
    /// generic isn't a function itself in all of them.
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
    call: usize,
    /// Each generic of the function that's called and what it's instantiated as, in order.
    types: Vec<(TypeId, TypeId)>,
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
/// `fn<T>(value: T) -> Bool`, isn't followed, since the type has generics of its own. Neither is a
/// value whose type was narrowed to one with `Any` in it, such as by `value is (Any, Any)`, since
/// it's not a generic anymore, and a guard on `Any` can check a function without an error.
pub(crate) fn check_generic_guards(ctx: &mut Compiler) {
    let GenericGuards {
        guards,
        instantiations,
    } = ctx.generic_guards().clone();

    if guards.is_empty() {
        return;
    }

    let mut calls_by_generic: HashMap<TypeId, Vec<(usize, bool)>> = HashMap::new();
    let mut calls = Vec::new();

    for (call, instantiation) in instantiations.iter().enumerate() {
        let mut types: Vec<_> = instantiation
            .generics
            .iter()
            .map(|(&generic, &ty)| (generic, ty))
            .collect();
        types.sort_unstable();

        let mut inner_generics = IndexSet::new();

        for &(generic, ty) in &types {
            inner_generics.extend(function_values(ctx.types_mut(), ty).generics);

            let ty = unwrap_semantic(ctx.types_mut(), ty, true);
            let is_function = matches!(ctx.ty(ty), Type::Function(_));

            calls_by_generic
                .entry(generic)
                .or_default()
                .push((call, is_function));
        }

        calls.push((types, inner_generics));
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

    for (call, (types, generics)) in calls.into_iter().enumerate() {
        let srcloc = &instantiations[call].srcloc;

        for &generic in &generics {
            uses.calls.entry(generic).or_default().push(call);
        }

        call_uses.push(CallUse {
            call,
            types,
            generics: generics
                .into_iter()
                .map(|generic| (generic, binding(generic, srcloc)))
                .collect(),
            srcloc,
        });
    }

    let mut checker = Checker {
        guards: guard_uses,
        calls: call_uses,
        uses,
        has_function: HashMap::new(),
    };

    for call in 0..instantiations.len() {
        if ctx.is_cancelled() {
            return;
        }

        checker.check_call(ctx, call);
    }
}

struct Checker<'a> {
    guards: Vec<GuardUse<'a>>,
    calls: Vec<CallUse<'a>>,
    uses: Uses,
    /// Whether each type that a generic was instantiated as has a function in it.
    has_function: HashMap<TypeId, bool>,
}

impl Checker<'_> {
    fn has_function(&mut self, ctx: &mut Compiler, ty: TypeId) -> bool {
        *self
            .has_function
            .entry(ty)
            .or_insert_with(|| function_values(ctx.types_mut(), ty).has_function)
    }

    /// Reports the guards that check a function that the call instantiates generics as, in one
    /// error.
    fn check_call(&mut self, ctx: &mut Compiler, call: usize) {
        let start = Instantiated {
            call,
            types: self.calls[call].types.clone(),
        };

        let mut visited = HashSet::from([start.clone()]);
        let mut queue = VecDeque::from([(start, 0)]);
        let mut new_types = 0;
        let mut checked = None;
        let mut guards: IndexMap<_, SrcLoc> = IndexMap::new();

        while let Some((instantiated, depth)) = queue.pop_front() {
            let mut functions = Vec::new();

            for &(generic, ty) in &instantiated.types {
                if self.has_function(ctx, ty) {
                    functions.push(generic);
                }
            }

            for index in used_by(&self.uses.guards, &functions) {
                let GuardUse { guard, generics } = &self.guards[index];
                let span = &guard.srcloc.span;
                let location = (guard.srcloc.source.kind.clone(), span.start, span.end);

                if guards.contains_key(&location) {
                    continue;
                }

                let mappings = instantiated.mappings(generics.iter().copied());

                if functions
                    .iter()
                    .any(|generic| mappings.contains_key(generic))
                    && let Some(types) = checks_function(ctx, guard, &mappings)
                {
                    checked.get_or_insert(types);
                    guards.insert(location, guard.srcloc.clone());
                }
            }

            for index in used_by(&self.uses.calls, &functions) {
                let next = &self.calls[index];
                let mappings = instantiated.mappings(
                    next.generics
                        .iter()
                        .map(|(&generic, &binding)| (generic, binding)),
                );

                if !functions
                    .iter()
                    .any(|generic| mappings.contains_key(generic))
                {
                    continue;
                }

                let mut types = Vec::with_capacity(next.types.len());
                let mut next_depth = depth;
                let mut passes_function = false;

                for &(generic, ty) in &next.types {
                    let inner = function_values(ctx.types_mut(), ty).generics;
                    let has_function = inner.iter().any(|generic| {
                        functions.contains(generic) && mappings.contains_key(generic)
                    });

                    // A generic that's passed on as it is stays the same type, so that calls which
                    // only do that are followed once
                    let ty = if let Some(&ty) = mappings.get(&resolve_refs(ctx.types_mut(), ty)) {
                        ty
                    } else if !inner.iter().any(|generic| mappings.contains_key(generic)) {
                        ty
                    } else if new_types == MAX_NEW_TYPES || depth == MAX_DEPTH {
                        // Without a function in it, the type can be left with generics in it
                        if has_function {
                            continue;
                        }
                        ty
                    } else {
                        new_types += 1;
                        next_depth = depth + 1;
                        substitute_with_mappings(ctx.types_mut(), ty, &mappings)
                    };

                    passes_function |= has_function;
                    types.push((generic, ty));
                }

                let next = Instantiated {
                    call: next.call,
                    types,
                };

                if passes_function
                    && visited.len() < MAX_FOLLOWED_CALLS
                    && visited.insert(next.clone())
                {
                    queue.push_back((next, next_depth));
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
}

impl Instantiated {
    /// What the call makes each of the generics, leaving out the ones that it doesn't say.
    fn mappings(
        &self,
        generics: impl Iterator<Item = (TypeId, Binding)>,
    ) -> HashMap<TypeId, TypeId> {
        generics
            .filter(|(_, binding)| binding.includes(self.call))
            .filter_map(|(generic, _)| {
                let index = self
                    .types
                    .binary_search_by_key(&generic, |&(generic, _)| generic)
                    .ok()?;
                Some((generic, self.types[index].1))
            })
            .collect()
    }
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

/// The types that the guard is between once its generics are mapped, if it checks a function then.
fn checks_function(
    ctx: &mut Compiler,
    guard: &GenericGuard,
    mappings: &HashMap<TypeId, TypeId>,
) -> Option<(TypeId, TypeId)> {
    let from = substitute_with_mappings(ctx.types_mut(), guard.from, mappings);
    let to = substitute_with_mappings(ctx.types_mut(), guard.to, mappings);
    let builtins = ctx.builtins().types;

    matches!(
        rue_types::check(ctx.types_mut(), &builtins, from, to),
        Err(CheckError::FunctionType)
    )
    .then_some((from, to))
}
