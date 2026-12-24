use std::collections::{HashMap, HashSet, VecDeque};
use std::ops::Range;

use indexmap::IndexMap;
use rue_diagnostic::{DiagnosticKind, Note, SrcLoc};
use rue_types::{
    CheckError, FunctionValues, Type, TypeId, function_values, resolve_refs,
    substitute_with_mappings, unwrap_semantic,
};

use crate::Compiler;

/// How many new types with a function in them are made from the one that a call instantiates a
/// generic as, by following the calls that pass it on as a part of another type.
const MAX_FUNCTION_TYPES: usize = 64;

/// How many times the type can be made a part of another one. A function that calls itself with a
/// larger type each time has no end of them.
const MAX_FUNCTION_DEPTH: usize = 8;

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

/// A type that a call instantiates a generic as.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
struct Instantiated {
    generic: TypeId,
    ty: TypeId,
    call: usize,
}

/// What uses each generic.
#[derive(Default)]
struct Uses<'a> {
    guards: HashMap<TypeId, Vec<(&'a GenericGuard, Binding)>>,
    /// The generics that are instantiated as types with each generic in them.
    passed_on: HashMap<TypeId, Vec<(Instantiated, Binding)>>,
}

/// Reports the calls that instantiate a generic as a function, if a type guard checks the function
/// at runtime. That's an error where the guard is on a function type, since how a function is
/// represented differs between debug and release builds (see [`CheckError::FunctionType`]), but a
/// guard on a generic is compiled without knowing whether it's one.
///
/// Each call that gives a generic a type with a function in it is followed on its own, to the
/// generics that are instantiated as types with that generic in them, and so on.
///
/// A generic function that's called through a value whose type is written out, such as
/// `fn<T>(value: T) -> Bool`, isn't followed, since the type has generics of its own.
pub(crate) fn check_generic_guards(ctx: &mut Compiler) {
    let GenericGuards {
        guards,
        instantiations,
    } = ctx.generic_guards().clone();

    if guards.is_empty() {
        return;
    }

    let mut calls_by_generic: HashMap<TypeId, Vec<(usize, bool)>> = HashMap::new();
    let mut functions: Vec<Vec<Instantiated>> = vec![Vec::new(); instantiations.len()];
    let mut passed_on = Vec::new();

    for (call, instantiation) in instantiations.iter().enumerate() {
        let mut generics: Vec<_> = instantiation.generics.iter().collect();
        generics.sort_unstable();

        for (&generic, &ty) in generics {
            let FunctionValues {
                has_function,
                generics,
            } = function_values(ctx.types_mut(), ty);
            let instantiated = Instantiated { generic, ty, call };
            let ty = unwrap_semantic(ctx.types_mut(), ty, true);
            let is_function = matches!(ctx.ty(ty), Type::Function(_));

            calls_by_generic
                .entry(generic)
                .or_default()
                .push((call, is_function));

            if has_function {
                functions[call].push(instantiated);
            }

            passed_on.extend(generics.into_iter().map(|inner| (inner, instantiated)));
        }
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

    for guard in &guards {
        for generic in function_values(ctx.types_mut(), guard.from).generics {
            let binding = binding(generic, &guard.srcloc);
            uses.guards
                .entry(generic)
                .or_default()
                .push((guard, binding));
        }
    }

    for (inner, instantiated) in passed_on {
        let binding = binding(inner, &instantiations[instantiated.call].srcloc);
        uses.passed_on
            .entry(inner)
            .or_default()
            .push((instantiated, binding));
    }

    for (call, functions) in functions.into_iter().enumerate() {
        if ctx.is_cancelled() {
            return;
        }

        if !functions.is_empty() {
            check_call(ctx, &uses, &instantiations[call].srcloc, functions);
        }
    }
}

/// Reports the guards that check a function that the call instantiates generics as, in one error.
fn check_call(ctx: &mut Compiler, uses: &Uses<'_>, call: &SrcLoc, functions: Vec<Instantiated>) {
    let mut visited: HashSet<Instantiated> = functions.iter().copied().collect();
    let mut queue: VecDeque<_> = functions
        .into_iter()
        .map(|function| (function, 0))
        .collect();
    let mut types = 0;
    let mut checked = None;
    let mut guards: IndexMap<_, &SrcLoc> = IndexMap::new();

    while let Some((function, depth)) = queue.pop_front() {
        let mappings = HashMap::from([(function.generic, function.ty)]);

        for &(guard, binding) in uses.guards.get(&function.generic).into_iter().flatten() {
            let span = &guard.srcloc.span;
            let location = (&guard.srcloc.source.kind, span.start, span.end);

            if !binding.includes(function.call) || guards.contains_key(&location) {
                continue;
            }

            if let Some(types) = checks_function(ctx, guard, &mappings) {
                checked.get_or_insert(types);
                guards.insert(location, &guard.srcloc);
            }
        }

        for &(outer, binding) in uses.passed_on.get(&function.generic).into_iter().flatten() {
            if !binding.includes(function.call) {
                continue;
            }

            // A generic that's passed on as it is stays the same type, so that calls which only do
            // that are followed once
            let (ty, depth) = if resolve_refs(ctx.types_mut(), outer.ty) == function.generic {
                (function.ty, depth)
            } else if types == MAX_FUNCTION_TYPES || depth == MAX_FUNCTION_DEPTH {
                continue;
            } else {
                types += 1;
                let ty = substitute_with_mappings(ctx.types_mut(), outer.ty, &mappings);
                (ty, depth + 1)
            };
            let outer = Instantiated { ty, ..outer };

            if visited.insert(outer) {
                queue.push_back((outer, depth));
            }
        }
    }

    if let Some((from, to)) = checked {
        let kind = DiagnosticKind::GenericFunctionTypeCheck(ctx.type_name(from), ctx.type_name(to));

        ctx.diagnostic_at(call.clone(), kind).notes.extend(
            guards
                .into_values()
                .map(|srcloc| Note::at(srcloc.clone(), "The value is checked here")),
        );
    }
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
