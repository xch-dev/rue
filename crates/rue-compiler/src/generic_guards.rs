use std::collections::{BTreeSet, HashMap, HashSet, VecDeque};

use indexmap::IndexMap;
use rue_diagnostic::{DiagnosticKind, Note, SrcLoc};
use rue_types::{
    CheckError, TypeId, contained_generics, contains_function_or_generic, substitute_with_mappings,
};

use crate::Compiler;

/// How many calls a type guard is followed through, from the function that it's in to the one that
/// says what the generic is.
const MAX_INSTANTIATION_DEPTH: usize = 16;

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
    /// The generics that are also the ones of the function that the call is in, since it calls
    /// itself. In the arguments, they're the function's own.
    pub recursive: HashSet<TypeId>,
}

impl Instantiation {
    /// Whether the location is in the arguments of the call, where a generic of the function that's
    /// called is only what this call instantiates it as, such as the type of `x` in
    /// `map(list, fn(x) => x is nil)`.
    fn binds(&self, generic: TypeId, srcloc: &SrcLoc) -> bool {
        self.generics.contains_key(&generic)
            && !self.recursive.contains(&generic)
            && self.srcloc.source.kind == srcloc.source.kind
            && self.srcloc.span.start <= srcloc.span.start
            && srcloc.span.end <= self.srcloc.span.end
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

/// A guard with the generics in its types replaced with what some calls instantiate them as.
struct PendingGuard {
    index: usize,
    from: TypeId,
    to: TypeId,
    /// The calls, from the one to the function that the guard is in.
    calls: Vec<usize>,
}

/// Reports the calls that instantiate a generic as a function, if a type guard checks the function
/// at runtime. That's an error where the guard is on a function type, since how a function is
/// represented differs between debug and release builds (see [`CheckError::FunctionType`]), but a
/// guard on a generic is compiled without knowing whether it's one.
pub(crate) fn check_generic_guards(ctx: &mut Compiler) {
    let GenericGuards {
        guards,
        instantiations,
    } = ctx.generic_guards().clone();

    let mut by_generic: IndexMap<TypeId, Vec<usize>> = IndexMap::new();
    let mut may_be_function = HashSet::new();

    for (index, instantiation) in instantiations.iter().enumerate() {
        for (&generic, &ty) in &instantiation.generics {
            by_generic.entry(generic).or_default().push(index);

            if contains_function_or_generic(ctx.types_mut(), ty) {
                may_be_function.insert(generic);
            }
        }
    }

    by_generic.retain(|generic, _| may_be_function.contains(generic));
    by_generic.sort_unstable_keys();

    let mut pending: VecDeque<PendingGuard> = guards
        .iter()
        .enumerate()
        .map(|(index, guard)| PendingGuard {
            index,
            from: guard.from,
            to: guard.to,
            calls: Vec::new(),
        })
        .collect();
    let mut visited = HashSet::new();
    let mut reported = HashSet::new();

    while let Some(guard) = pending.pop_front() {
        let generics = contained_generics(ctx.types_mut(), guard.from, by_generic.keys().copied());

        if generics.is_empty() || guard.calls.len() > MAX_INSTANTIATION_DEPTH {
            continue;
        }

        let last_call = guard.calls.last().copied();
        let name = ctx.type_name(guard.from);

        if !visited.insert((guard.index, last_call, name, generics.clone())) {
            continue;
        }

        let guard_srcloc = &guards[guard.index].srcloc;
        let srcloc = last_call.map_or(guard_srcloc, |call| &instantiations[call].srcloc);
        let mut calls: BTreeSet<usize> = BTreeSet::new();

        for generic in generics {
            let all = &by_generic[&generic];
            let mut binding = all
                .iter()
                .filter(|&&call| instantiations[call].binds(generic, srcloc))
                .peekable();

            if binding.peek().is_some() {
                calls.extend(binding);
            } else {
                calls.extend(all);
            }
        }

        for call in calls {
            // A function that calls itself can instantiate its generic as a larger type each time
            if guard.calls.iter().filter(|&&other| other == call).count() > 1 {
                continue;
            }

            let instantiation = &instantiations[call];
            let from =
                substitute_with_mappings(ctx.types_mut(), guard.from, &instantiation.generics);
            let to = substitute_with_mappings(ctx.types_mut(), guard.to, &instantiation.generics);
            let builtins = ctx.builtins().types;

            if let Err(CheckError::FunctionType) =
                rue_types::check(ctx.types_mut(), &builtins, from, to)
            {
                if reported.insert((guard.index, call)) {
                    let from = ctx.type_name(from);
                    let to = ctx.type_name(to);
                    let kind = DiagnosticKind::GenericFunctionTypeCheck(from, to);

                    ctx.diagnostic_at(instantiation.srcloc.clone(), kind)
                        .notes
                        .push(Note::at(guard_srcloc.clone(), "The value is checked here"));
                }

                continue;
            }

            let mut calls = guard.calls.clone();
            calls.push(call);
            pending.push_back(PendingGuard {
                index: guard.index,
                from,
                to,
                calls,
            });
        }
    }
}
