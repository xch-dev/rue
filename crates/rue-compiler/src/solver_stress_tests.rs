//! Step bounds for solving the generics of very wide calls. Each one counts the recursive
//! operations on types (`rue_types::count_steps`) while a generated program compiles, so a change
//! that makes the solver repeat work fails here rather than only making the stress snapshots slow.

use std::fmt::Write;

use rue_types::count_steps;

use crate::test_utils::compile;

/// A call that passes `swap` as each of `count` arguments, whose generics all take the same value,
/// so that each argument's instance is solved with the others.
fn passed_generic_functions(count: usize) -> String {
    let generics: Vec<String> = (0..count).map(|i| format!("B{i}")).collect();
    let params: Vec<String> = (0..count)
        .map(|i| format!("    f{i}: fn(a: A) -> B{i},\n"))
        .collect();
    let args = "        swap,\n".repeat(count);

    format!(
        "
fn swap<T, U>(pair: (T, U)) -> (U, T) {{
    (pair.rest, pair.first)
}}

fn fan<A, {}>(
    value: A,
{}) -> A {{
    value
}}

fn main() -> Int {{
    let result = fan(
        (1, nil),
{args}    );
    result.first
}}
",
        generics.join(", "),
        params.concat(),
    )
}

fn steps(source: &str) -> usize {
    let (compiled, steps) = count_steps(|| compile(source));
    assert_eq!(compiled.errors(), Vec::<String>::new());
    steps
}

/// Each solve used to pass bounds on to the instances again for the same inference, up to three
/// times before each argument, and the argument order substituted each mapping once per generic.
/// Main took about 505,000 steps here (3,300,000 for 120 arguments), about 447,000 with only the
/// substitution put back, and about 162,000 with only the instances' cache turned off. Steps don't
/// count the walks `Inference::resolve_instances` makes, so its index isn't measured here.
#[test]
fn passed_generic_functions_are_instantiated_once_per_inference() {
    let steps = steps(&passed_generic_functions(60));
    assert!(steps < 125_000, "took {steps} steps");
}

/// A chain of `count` generics where each one is passed `first_of` for every later one, so that
/// the lower bounds passed down through `first_of`'s compound upper bound `(T, T)` reach each
/// generic through every earlier one, one round at a time.
fn dense_compound_chain(count: usize) -> String {
    let generics: Vec<String> = (0..count).map(|i| format!("G{i}")).collect();
    let mut params = String::new();
    let mut args = String::new();

    for i in 0..count {
        for j in i + 1..count {
            writeln!(params, "    f{i}_{j}: fn(a: G{i}) -> G{j},").unwrap();
            args.push_str("        first_of,\n");
        }
    }

    let mut pairs = String::new();

    for k in 1..=count {
        writeln!(pairs, "    let p{k} = (p{}, p{});", k - 1, k - 1).unwrap();
    }

    format!(
        "
fn first_of<T>(pair: (T, T)) -> T {{
    pair.first
}}

fn chain<{}>(
    value: G0,
{params}) -> G0 {{
    value
}}

fn main() -> Int {{
    let p0 = 1;
{pairs}    let _result = chain(
        p{count},
{args}    );
    1
}}
",
        generics.join(", "),
    )
}

/// Each round of passing lower bounds down compared every member of each generic's expanded lower
/// bounds again, though only the new ones can pass on anything new. Main took about 3,150,000
/// steps here (684,000 for 12 generics), about 2,890,000 with only the solver's instances cached,
/// and about 1,450,000 without the cache of which bounds are equivalent.
#[test]
fn dense_compound_chain_compares_new_members_once() {
    let steps = steps(&dense_compound_chain(16));
    assert!(steps < 1_380_000, "took {steps} steps");
}

/// A chain of `count` generics that each take the pair `(5, 5)` and are inferred through every
/// earlier one by `identity`, with `five_pair` bounding the last, so each one's union of lower
/// bounds is built from the unions of all the ones before it.
fn dense_pair_chain(count: usize) -> String {
    let generics: Vec<String> = (0..count).map(|i| format!("G{i}")).collect();
    let mut params = String::new();

    for i in 0..count {
        writeln!(params, "    v{i}: G{i},").unwrap();
    }

    let mut args = "        (5, 5),\n".repeat(count);

    for i in 0..count {
        for j in i + 1..count {
            writeln!(params, "    f{i}_{j}: fn(a: G{i}) -> G{j},").unwrap();
            args.push_str("        identity,\n");
        }
    }

    format!(
        "
fn identity<U>(value: U) -> U {{
    value
}}

fn five_pair(value: (5, 5)) -> Int {{
    value.first
}}

fn chain<{}>(
{params}    last: fn(b: G{}) -> Int,
) -> Int {{
    1
}}

fn main() -> Int {{
    chain(
{args}        five_pair,
    )
}}
",
        generics.join(", "),
        count - 1,
    )
}

/// Each generic's union held a copy of `(5, 5)` for every path to it through the earlier ones, so
/// it doubled in size with each generic, and comparing two of them compared every member of one
/// with every member of the other. Main took about 3,040,000 steps here, and 269,000 for 8
/// generics.
#[test]
fn dense_pair_chain_unions_stay_flat() {
    let steps = steps(&dense_pair_chain(10));
    assert!(steps < 100_000, "took {steps} steps");
}

/// A call with `count` parameters `p{i}: T{i} | (T{i}, T{i + 1})`, each passed a `5 | (5, 5)`, so
/// that `(5, 5)` matches both members of every union, and a last parameter that gives the last
/// generic a candidate outside of them. `T0` is only `5` with the members' candidates left out
/// (`Inference::implied_members`), which is then done each time the generics are resolved. It
/// once scanned every member left out for every candidate, which took 47 seconds in release with
/// 120 parameters (0.3 seconds on main). Steps only count its comparisons, which are memoized, so
/// this pins those, and that it compiles. The lints for overlapping union members compare the
/// members of each union that's written, which takes about 1,200 more (99,400 without them).
fn chained_member_unions(count: usize) -> String {
    let generics: Vec<String> = (0..=count).map(|i| format!("T{i}")).collect();
    let params: Vec<String> = (0..count)
        .map(|i| format!("    p{i}: T{i} | (T{i}, T{}),\n", i + 1))
        .collect();
    let args = "        value,\n".repeat(count);

    format!(
        "
fn chain<{}>(
{}    last: T{count},
) -> T0 {{
    unchecked_cast(p0)
}}

fn main() -> Int {{
    let value: 5 | (5, 5) = 5;
    let result: 5 = chain(
{args}        5,
    );
    result + 0
}}
",
        generics.join(", "),
        params.concat(),
    )
}

#[test]
fn chained_member_unions_stay_linear() {
    let steps = steps(&chained_member_unions(60));
    assert!(steps < 105_000, "took {steps} steps");
}

/// A call with `count` untyped lambdas as the elements of one list argument, each of which waits
/// for the value after the list, since its body applies an operator to its parameter. `recursive`
/// has the call in the callee's own body, and `pairs` has each lambda as the first element of a
/// pair with the value it's applied to.
fn waiting_element_lambdas(count: usize, recursive: bool, pairs: bool) -> String {
    let elements: Vec<String> = (0..count)
        .map(|i| {
            if pairs {
                format!("(fn(x{i}) => x{i} + {i}, {i})")
            } else {
                format!("fn(x{i}) => x{i} + {i}")
            }
        })
        .collect();
    let elements = elements.join(", ");
    let element = if pairs {
        "(fn(x: T) -> U, T)"
    } else {
        "fn(x: T) -> U"
    };
    let (call, argument) = if recursive {
        ("wide([ELEMENTS], 5, depth - 1)", "[FIRST]")
    } else {
        ("0", "[ELEMENTS]")
    };

    format!(
        "
fn wide<T, U>(elements: List<{element}>, value: T, depth: Int) -> Int {{
    if depth > 0 {{
        return {call};
    }}

    0
}}

fn main() -> Int {{
    wide({argument}, 5, 1)
}}
"
    )
    .replace("ELEMENTS", &elements)
    .replace(
        "FIRST",
        if pairs {
            "(fn(x: Int) => x, 1)"
        } else {
            "fn(x: Int) => x"
        },
    )
}

/// The lambdas that are ready together are compiled against one solve of the call, and their
/// arguments' candidates are replaced once. Solving the call again for each lambda took time
/// that grew with the square of their number, as compiling each where it was once did: 400
/// lambdas in a call that isn't recursive took 29 seconds in release.
#[test]
fn waiting_element_lambdas_are_solved_for_together() {
    for (recursive, pairs, bound) in [
        (false, false, 45_000),
        (false, true, 75_000),
        (true, false, 52_000),
        (true, true, 100_000),
    ] {
        let steps = steps(&waiting_element_lambdas(200, recursive, pairs));
        assert!(
            steps < bound,
            "took {steps} steps (recursive: {recursive}, pairs: {pairs})"
        );
    }
}

/// Calls that are each in a lambda that's passed to the previous one, where both of a call's
/// generics are made of both of the previous one's. The guard in the innermost lambda is only
/// known to not check the function that's passed to `outer` from what the generics are.
fn nested_generic_guards(count: usize) -> String {
    let mut functions = String::new();
    let mut body = format!("(value, k{}) is ((3, Any), Any)", count - 1);

    for i in (0..count).rev() {
        writeln!(
            functions,
            "fn call{i}<K, V>(call: (fn(k: K, v: V) -> Bool, (K, V))) -> Bool {{
    call.first(call.rest.first, call.rest.rest)
}}"
        )
        .unwrap();

        let args = if i == 0 {
            "((1, 2), 2)".to_string()
        } else {
            let outer = i - 1;
            format!("((k{outer}, v{outer}), (v{outer}, k{outer}))")
        };

        body = format!("call{i}((fn(k{i}, v{i}) => {body}, {args}))");
    }

    format!(
        "
{functions}
fn outer<U>(value: U) -> Bool {{
    {body}
}}

fn main() -> Bool {{
    outer(((1, 2), fn() => 1))
}}
"
    )
}

/// The types of each call used to be substituted on their own, so that they didn't share the types
/// of the previous call, and doubled in size for each one.
#[test]
fn nested_generic_guards_share_types() {
    let steps = steps(&nested_generic_guards(16));
    assert!(steps < 20_000, "took {steps} steps");
}

/// Calls of a function that calls itself with its generics in another order and as parts of larger
/// types, so each of them can lead to very many instantiations.
fn recursive_generic_guards(calls: usize) -> String {
    let calls: Vec<_> = (0..calls)
        .map(|i| format!("build(n, (1, {i}), (fn() => n, 1), (3, {i}))"))
        .collect();

    format!(
        "
fn build<A, B, C>(n: Int, a: A, b: B, c: C) -> Bool {{
    if n > 0 {{
        build(n - 1, (a, b), c, a) || build(n - 2, b, c, a)
    }} else {{
        ((a, b), c) is ((nil, nil), 0)
    }}
}}

fn main(n: Int) -> Bool {{
    {}
}}
",
        calls.join(" || ")
    )
}

/// The limits used to be for each call on its own, so 100 of these calls took 1.4 GB.
#[test]
fn recursive_generic_guards_are_limited_for_the_whole_program() {
    let steps = steps(&recursive_generic_guards(100));
    assert!(steps < 800_000, "took {steps} steps");
}

/// Functions that each call the next one from many places with the same generics.
fn repeated_generic_calls(functions: usize, calls: usize) -> String {
    let mut source = "fn call0<T>(value: T) -> Bool { value is (3, Any) }\n".to_string();

    for i in 1..functions {
        let calls = vec![format!("call{}(value)", i - 1); calls].join(" || ");
        writeln!(source, "fn call{i}<T>(value: T) -> Bool {{ {calls} }}").unwrap();
    }

    let last = functions - 1;
    let calls: Vec<_> = (0..calls)
        .map(|i| format!("call{last}(({i}, fn() => {i}))"))
        .collect();

    writeln!(source, "fn main() -> Bool {{ {} }}", calls.join(" || ")).unwrap();
    source
}

/// Each function used to be followed again for each call of it, so this took time that grew with
/// the square of the calls in each function.
#[test]
fn repeated_generic_calls_are_followed_once() {
    let steps = steps(&repeated_generic_calls(10, 60));
    assert!(steps < 150_000, "took {steps} steps");
}

/// Each guard in a condition is on what the ones before it leave. That used to be recorded again for
/// each of them, so it doubled for each guard, and 24 of them took gigabytes.
#[test]
fn conditions_with_generic_guards_are_linear() {
    let join = |count: usize, operator: &str, guard: &dyn Fn(usize) -> String| {
        (0..count).map(guard).collect::<Vec<_>>().join(operator)
    };
    let or = join(12, " || ", &|i| format!("value is {i}"));
    let and = join(12, " && ", &|i| format!("!(value is {i})"));
    let either = |i| format!("value is {i} || value is ({i}, 2)");
    let chain = join(6, " else ", &|i| format!("if {} {{ {i} }}", either(i)));
    let early = join(6, "\n", &|i| format!("if {} {{ return {i}; }}", either(i)));

    let steps = steps(&format!(
        "
fn any<T>(value: T) -> Bool {{ {or} }}
fn none<T>(value: T) -> Bool {{ {and} }}
fn chain<T>(value: T) -> Int {{ {chain} else {{ 6 }} }}
fn early<T>(value: T) -> Int {{ {early} 6 }}

fn main(value: Bytes32) -> Bool {{
    any(value) || none(value) || chain(value) == early(value)
}}
"
    ));
    assert!(steps < 9_000, "took {steps} steps");
}
