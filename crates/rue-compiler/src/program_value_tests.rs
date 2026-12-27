//! A function that's used as a value is the program it's compiled to on its own, so its tree hash
//! is the same in a const expression, at runtime in any other program, and from `rue build`.

use std::path::Path;

use clvm_utils::tree_hash;
use clvmr::{Allocator, ChiaDialect, NodePtr, run_program};
use rue_diagnostic::{DiagnosticKind, DiagnosticSeverity, SourceKind};
use rue_lir::ClvmTarget;
use rue_options::CompilerOptions;

use crate::test_utils::{Compiled, compile_with_options, run_with_solution};

/// The standard library's `tree_hash`, which the tests don't compile.
const TREE_HASH: &str = "
fn hash(value: Any) -> Bytes32 {
    if value is Bytes {
        sha256(1 as Bytes + value)
    } else {
        sha256(2 as Bytes + hash(value.first) + hash(value.rest))
    }
}
";

/// The program of the export.
fn export(compiled: &mut Compiled, allocator: &mut Allocator, name: &str) -> NodePtr {
    let kind = SourceKind::File("main.rue".to_string());
    let exports = compiled
        .tree
        .exports(
            &mut compiled.ctx,
            allocator,
            Some(&kind),
            Some(name),
            Path::new("."),
        )
        .unwrap();
    let [export] = exports.as_slice() else {
        panic!("`{name}` is exported once");
    };
    export.ptr
}

/// The tree hash of the export's program, as `rue build --hash` prints it, with the options.
fn build_hash(source: &str, options: CompilerOptions, name: &str) -> String {
    let mut compiled = compile_with_options(source, options);
    compiled.assert_no_errors();
    let mut allocator = Allocator::new();
    let program = export(&mut compiled, &mut allocator, name);
    format!("0x{}", tree_hash(&allocator, program))
}

/// What the export returns for the solution, compiled with the options.
fn output(source: &str, options: CompilerOptions, name: &str, solution: &str) -> String {
    let mut compiled = compile_with_options(source, options);
    compiled.assert_no_errors();
    let mut allocator = Allocator::new();
    let program = export(&mut compiled, &mut allocator, name);
    run_with_solution(&mut allocator, program, solution).unwrap()
}

/// `helper` is called twice in `puzzle`, which inlines it when it's built on its own. Before
/// functions used as values were built on their own, a const expression didn't inline it, so
/// the hash it found was that of a different program.
const HELPER_CALLED_TWICE: &str = "
fn helper(x: Int) -> Int {
    x * 2 + 1
}

export fn puzzle(x: Int) -> Int {
    helper(x) + helper(x + 1)
}

export fn const_hash() -> Bytes32 {
    const { hash(puzzle) }
}

export fn runtime_hash() -> Bytes32 {
    hash(puzzle)
}

export fn value() -> fn(x: Int) -> Int {
    puzzle
}
";

#[test]
fn const_and_runtime_hashes_are_the_hash_of_the_release_build() {
    let source = format!("{TREE_HASH}{HELPER_CALLED_TWICE}");
    let expected = build_hash(&source, CompilerOptions::default(), "puzzle");

    // The program is built for release in a debug build too, so a test sees the hash of the
    // program that's deployed
    for options in [CompilerOptions::default(), CompilerOptions::debug()] {
        for name in ["const_hash", "runtime_hash"] {
            assert_eq!(
                output(&source, options, name, "()"),
                expected,
                "{name} ({options:?})"
            );
        }
    }
}

#[test]
fn function_value_is_the_release_build() {
    let source = format!("{TREE_HASH}{HELPER_CALLED_TWICE}");
    let expected = build_hash(&source, CompilerOptions::default(), "puzzle");

    for options in [CompilerOptions::default(), CompilerOptions::debug()] {
        let mut compiled = compile_with_options(&source, options);
        compiled.assert_no_errors();
        let mut allocator = Allocator::new();
        let program = export(&mut compiled, &mut allocator, "value");
        let dialect = ChiaDialect::new(ClvmTarget::default().flags());
        let value = run_program(&mut allocator, &dialect, program, NodePtr::NIL, u64::MAX)
            .unwrap()
            .1;

        assert_eq!(
            format!("0x{}", tree_hash(&allocator, value)),
            expected,
            "{options:?}"
        );
    }
}

/// `other` calls `helper` with large arguments, so inlining it there makes `other` larger, and it
/// isn't. `puzzle` is smaller with it inlined. Lowered as part of `other`, `puzzle` would have
/// called `helper` instead, and been a different program.
const INLINED_DIFFERENTLY: &str = "
fn helper(x: Int) -> Int {
    x * x * x + x * 3 + x * 7 + 11
}

export fn puzzle(x: Int) -> Int {
    helper(x) + helper(x)
}

export fn other(a: Int, b: Int, c: Int, d: Int) -> (Int, Bytes32) {
    let total = helper(a * b + c * d + a * c + b * d) + helper(b * c + a * d)
        + helper(c * a + d * b + 5) + helper(d * a + b * c + a)
        + helper(a + b + c + d + 9) + helper(a * b * c * d);
    (total, hash(puzzle))
}
";

#[test]
fn runtime_hash_ignores_what_the_other_program_inlines() {
    let source = format!("{TREE_HASH}{INLINED_DIFFERENTLY}");
    let expected = build_hash(&source, CompilerOptions::default(), "puzzle");

    for options in [CompilerOptions::default(), CompilerOptions::debug()] {
        let output = output(&source, options, "other", "(1 2 3 4)");
        assert_eq!(output, format!("(43851 . {expected})"), "{options:?}");
    }
}

#[test]
fn const_hash_uses_the_target() {
    // `LIMITS` keeps the products from being folded into one, and hard fork 2 changes the opcode
    // of `secp256k1_verify`, so each target compiles the puzzles to a different program
    let source = format!(
        "{TREE_HASH}
export fn product(x: Int) -> Int {{
    2 * x * 3
}}

export fn verify(public_key: K1PublicKey, message: Bytes32, signature: K1Signature) {{
    secp256k1_verify(public_key, message, signature);
}}

export fn product_hash() -> Bytes32 {{
    const {{ hash(product) }}
}}

export fn verify_hash() -> Bytes32 {{
    const {{ hash(verify) }}
}}
"
    );

    let today = CompilerOptions {
        operand_limits: false,
        ..CompilerOptions::default()
    };
    let operand_limits = CompilerOptions {
        operand_limits: true,
        ..today
    };
    let hard_fork_2 = CompilerOptions {
        hard_fork_2: true,
        ..today
    };

    for (puzzle, other) in [("product", operand_limits), ("verify", hard_fork_2)] {
        assert_ne!(
            build_hash(&source, today, puzzle),
            build_hash(&source, other, puzzle),
            "{puzzle} is the same program for both targets"
        );

        for options in [today, other, CompilerOptions::debug(), other.release()] {
            assert_eq!(
                output(&source, options, &format!("{puzzle}_hash"), "()"),
                build_hash(&source, options.release(), puzzle),
                "{puzzle} ({options:?})"
            );
        }
    }
}

#[test]
fn generic_function_value_is_the_same_program_for_each_type() {
    let source = format!(
        "{TREE_HASH}
fn id<T>(value: T) -> T {{
    value
}}

export const ID: fn(value: Int) -> Int = id;

export fn ints() -> Bytes32 {{
    hash(id::<Int>)
}}

export fn bytes() -> Bytes32 {{
    const {{ hash(id::<Bytes>) }}
}}
"
    );

    let expected = build_hash(&source, CompilerOptions::default(), "ID");

    for name in ["ints", "bytes"] {
        assert_eq!(
            output(&source, CompilerOptions::default(), name, "()"),
            expected,
            "{name}"
        );
    }
}

/// Compiles the source after `TREE_HASH`, and returns the function named by each error about a
/// function that's used as a value where it isn't the program it's built as.
fn program_value_errors(source: &str) -> Vec<String> {
    let compiled =
        compile_with_options(&format!("{TREE_HASH}{source}"), CompilerOptions::default());

    compiled
        .diagnostics
        .iter()
        .filter(|diagnostic| diagnostic.severity == DiagnosticSeverity::Error)
        .map(|diagnostic| match &diagnostic.kind {
            DiagnosticKind::RecursiveProgramValue(name) => name.clone(),
            DiagnosticKind::CyclicProgramValue(name, other) => format!("{name} and {other}"),
            kind => panic!("unexpected error: {kind}"),
        })
        .collect()
}

#[test]
fn functions_that_call_each_other_as_values_are_closures() {
    // Neither program could contain the other, so they're built at runtime, which is fine since
    // they're only called
    let source = "
fn ping(n: Int) -> Int {
    if n > 0 { call(pong, n - 1) + 1 } else { 10 }
}

fn pong(n: Int) -> Int {
    if n > 0 { call(ping, n - 1) + 1 } else { 20 }
}

fn call(f: fn(n: Int) -> Int, n: Int) -> Int {
    f(n)
}

export fn main(n: Int) -> (Int, Int) {
    (call(ping, n), call(pong, n))
}
";

    for options in [CompilerOptions::default(), CompilerOptions::debug()] {
        assert_eq!(
            output(source, options, "main", "(3)"),
            "(23 . 13)",
            "{options:?}"
        );
    }
}

#[test]
fn function_that_exposes_its_own_program_is_an_error() {
    // Each of them hashed a different program from the one that `puzzle` is built as
    for (description, source) in [
        (
            "directly",
            "export fn puzzle(x: Int) -> Bytes32 { hash(puzzle) }",
        ),
        (
            "an extern function",
            "export extern fn puzzle(x: Int) -> Bytes32 { hash(puzzle) }",
        ),
        (
            "a cast",
            "export fn puzzle(x: Int) -> Bytes32 { hash(puzzle as Any) }",
        ),
        (
            "an instantiated generic",
            "fn puzzle<T>(x: T) -> Bytes32 { hash(puzzle::<Int>) }
            export fn main() -> Bytes32 { puzzle(1) }",
        ),
        (
            "a helper it calls",
            "fn helper() -> Bytes32 { hash(puzzle) }
            export fn puzzle(x: Int) -> Bytes32 { helper() }",
        ),
        (
            "the parameter of a helper",
            "fn hash_of(f: fn(x: Int) -> Bytes32) -> Bytes32 { hash(f) }
            export fn puzzle(x: Int) -> Bytes32 { hash_of(puzzle) }",
        ),
        (
            "a generic parameter that's passed on twice",
            "fn outer<T>(value: T) -> Bytes32 { inner(value) }
            fn inner<T>(value: T) -> Bytes32 { let copy = value; hash(copy) }
            export fn puzzle(x: Int) -> Bytes32 { outer(puzzle) }",
        ),
        (
            "a helper that returns its second argument",
            "fn second(a: Any, b: Any) -> Any { b }
            export fn puzzle(x: Int) -> Bytes32 { hash(second(x, puzzle)) }",
        ),
        (
            "an argument that isn't used",
            "fn second(a: Any, b: Any) -> Any { b }
            export fn puzzle(x: Int) -> Any { second(hash(puzzle), x) }",
        ),
        (
            "a rest parameter",
            "fn hash_all(...values: List<Any>) -> Bytes32 { hash(values) }
            export fn puzzle(x: Int) -> Bytes32 { hash_all(...[puzzle]) }",
        ),
        (
            "a binding",
            "export fn puzzle(x: Int) -> Bytes32 { let p = puzzle; hash(p) }",
        ),
        (
            "an inline binding",
            "export fn puzzle(x: Int) -> Bytes32 { inline let p = puzzle; hash(p) }",
        ),
        (
            "a branch",
            "export fn puzzle(x: Int) -> Bytes32 { hash(if x > 0 { puzzle } else { other }) }
            fn other(x: Int) -> Bytes32 { hash(x) }",
        ),
        (
            "a lambda",
            "export fn puzzle(x: Int) -> Bytes32 {
                let hash_self = fn(y: Int) => hash((y, puzzle));
                hash_self(x)
            }",
        ),
        (
            "a list",
            "export fn puzzle(x: Int) -> Bytes32 { hash([puzzle, puzzle]) }",
        ),
        (
            "a function it hashes, which calls it",
            "export fn first(x: Int) -> Bytes32 { hash(puzzle) }
            export fn puzzle(x: Int) -> Bytes32 { if x > 0 { first(x) } else { hash(1) } }",
        ),
        (
            "a field",
            "struct Wrapper { program: Any, amount: Int }
            export fn puzzle(x: Int) -> Bytes32 {
                let wrapper = Wrapper { program: puzzle, amount: x };
                hash(wrapper.program)
            }",
        ),
        (
            "a function it calls as a value",
            "export fn puzzle(x: Int) -> Bytes32 { call(hash, puzzle) }
            fn call(f: fn(value: Any) -> Bytes32, value: Any) -> Bytes32 { f(value) }",
        ),
        (
            "an unchecked cast",
            "export fn puzzle(x: Int) -> Bytes32 { sha256(unchecked_cast::<Bytes>(puzzle)) }",
        ),
        (
            "a return statement",
            "fn get(b: Bool) -> fn(x: Int) -> Bytes32 { if b { return puzzle; } return puzzle; }
            export fn puzzle(x: Int) -> Bytes32 { hash(get(x > 0)) }",
        ),
        (
            "the result of a function that's a value",
            "fn hash_result(f: fn() -> fn(x: Int) -> Bytes32) -> Bytes32 { hash(f()) }
            fn get() -> fn(x: Int) -> Bytes32 { puzzle }
            export fn puzzle(x: Int) -> Bytes32 { hash_result(get) }",
        ),
        (
            "a lambda that's called where it's written",
            "export fn puzzle(x: Int) -> Bytes32 { (fn(p: Any) => hash(p))(puzzle) }",
        ),
        (
            "an unchecked cast in a field",
            "struct State { amount: Int, program: Bytes }
            export fn puzzle(x: Int) -> Bytes32 {
                let state = State { amount: x, program: unchecked_cast::<Bytes>(puzzle) };
                let { program } = state;
                hash(program)
            }",
        ),
        (
            "an item of a list",
            "export fn puzzle(x: Int) -> List<Bytes32> { for f in [other, puzzle] { hash(f) } }
            fn other(x: Int) -> List<Bytes32> { [hash(x)] }",
        ),
        (
            "the default value of a field",
            "struct State { amount: Int, program: Any = puzzle }
            export fn puzzle(x: Int) -> Bytes32 {
                let state = State { amount: x };
                hash(state.program)
            }",
        ),
        (
            "a guard on the pair it's in",
            "export fn puzzle(x: Int) -> Bool { let v: (Int, Any) = (x, puzzle); v is (Int, Bytes) }",
        ),
        (
            "what it returns when it's called as a value",
            "export fn puzzle(x: Int) -> Any { puzzle }
            fn main(x: Int) -> Bytes32 { let f: fn(x: Int) -> Any = puzzle; hash(f(x)) }",
        ),
        (
            "what it returns when it's called as a value in a const expression",
            "export fn puzzle(x: Int) -> Any { puzzle }
            fn main() -> Bytes32 { const { let f: fn(x: Int) -> Any = puzzle; hash(f(1)) } }",
        ),
        (
            "a function it's given when it's called as a value",
            "export fn puzzle(f: fn(v: Any) -> Bytes32) -> Bytes32 { f(puzzle) }
            fn call(f: fn(f: fn(v: Any) -> Bytes32) -> Bytes32) -> Bytes32 { f(fn(v) => hash(v)) }
            fn main() -> Bytes32 { call(puzzle) }",
        ),
        (
            "the output of an inner puzzle",
            "export fn puzzle(x: Int) -> List<Any> { [x, puzzle] }
            fn outer(inner: fn(x: Int) -> List<Any>, x: Int) -> Bytes32 { hash(inner(x)) }
            fn main() -> Bytes32 { outer(puzzle, 1) }",
        ),
        (
            "a tree that's built by recursion",
            "fn repeat(count: Int, f: Any) -> List<Any> {
                if count > 0 { [f, ...repeat(count - 1, f)] } else { [] }
            }
            export fn puzzle(x: Int) -> Bytes32 { hash(repeat(x, puzzle)) }",
        ),
        (
            "a list that's spread over the parameters of a function that doesn't expect one",
            "fn second(a: Any, b: Any) -> Bytes32 { hash(b) }
            fn apply(f: fn(...args: List<Any>) -> Bytes32, args: List<Any>) -> Bytes32 { f(...args) }
            export fn puzzle(x: Int) -> Bytes32 { apply(unchecked_cast(second), [x, puzzle]) }",
        ),
        (
            "a function it returns from",
            "fn get() -> fn(x: Int) -> Bytes32 { puzzle }
            export fn puzzle(x: Int) -> Bytes32 { hash(get()) }",
        ),
        (
            "part of what it returns when it calls itself",
            "export fn puzzle(x: Int) -> Any {
                if x > 0 {
                    let (_, program): (Int, Any) = (x, puzzle(x - 1));
                    hash(program)
                } else {
                    puzzle
                }
            }",
        ),
        (
            "a function in the solution",
            "export fn puzzle(f: fn(value: Any) -> Bytes32) -> Bytes32 { f(puzzle) }",
        ),
        (
            "a function in a struct in the solution",
            "struct Solution { amount: Int, run: fn(amount: Int, ...rest: List<Any>) -> Bytes32 }
            export fn puzzle(solution: Solution) -> Bytes32 {
                let { run, amount } = solution;
                run(amount, ...[amount, puzzle])
            }",
        ),
        (
            "a function that one in the solution returns",
            "type Hash = fn(value: Any) -> Bytes32;
            export fn puzzle(get_hash: fn() -> Hash) -> Bytes32 { get_hash()(puzzle) }",
        ),
        (
            "a function in the solution that a helper calls",
            "struct Solution { hash: fn(value: Any) -> Bytes32 }
            type Puzzle = fn(solution: Solution) -> Bytes32;
            fn apply(f: fn(value: Puzzle) -> Bytes32, value: Puzzle) -> Bytes32 { f(value) }
            export fn puzzle(solution: Solution) -> Bytes32 { apply(solution.hash, puzzle) }",
        ),
        (
            "a function that's given to a lambda by one in the solution",
            "type Hash = fn(value: Any) -> Bytes32;
            export fn puzzle(run: fn(callback: fn(hash: Hash) -> Bytes32) -> Bytes32) -> Bytes32 {
                run(fn(hash: Hash) => hash(puzzle))
            }",
        ),
        (
            "what a lambda returns to a function in the solution",
            "export fn puzzle(run: fn(callback: fn() -> Any) -> Bytes32) -> Bytes32 {
                run(fn(): Any => puzzle)
            }",
        ),
        (
            "what a lambda returns to a function in the solution that takes any value",
            "export fn puzzle(run: fn(value: Any) -> Bytes32) -> Bytes32 { run(fn() => puzzle) }",
        ),
        (
            "what a lambda somewhere in a list returns to a function in the solution",
            "type Get = fn() -> Any;
            fn repeat(count: Int, value: Get) -> List<Get> {
                if count > 0 { [value, ...repeat(count - 1, value)] } else { [] }
            }
            export fn puzzle(x: Int, run: fn(callbacks: List<Get>) -> Bytes32) -> Bytes32 {
                run(repeat(x, fn(): Any => puzzle))
            }",
        ),
        (
            "what a lambda returns to a function in the solution, for the second place it's in",
            "type Puzzle = fn(run: Run) -> Bytes32;
            type Run = fn(callbacks: (fn() -> Puzzle, fn() -> Any)) -> Bytes32;
            export fn puzzle(run: Run) -> Bytes32 { let f = fn(): Puzzle => puzzle; run((f, f)) }",
        ),
        (
            "what a lambda returns to a function in the solution, for the first place it's in",
            "type Puzzle = fn(run: Run) -> Bytes32;
            type Run = fn(callbacks: (fn() -> Any, fn() -> Puzzle)) -> Bytes32;
            export fn puzzle(run: Run) -> Bytes32 { let f = fn(): Puzzle => puzzle; run((f, f)) }",
        ),
        (
            "a list from a helper that's given to a function in the solution",
            "fn repeat(count: Int, value: Any) -> List<Any> {
                if count > 0 { [value, ...repeat(count - 1, value)] } else { [] }
            }
            export fn puzzle(x: Int, run: fn(values: Any) -> Bytes32) -> Bytes32 {
                run(repeat(x, puzzle))
            }",
        ),
        (
            "a value in the solution that's cast to a function",
            "export fn puzzle(run: Any) -> Bytes32 {
                unchecked_cast::<fn(value: Any) -> Bytes32>(run)(puzzle)
            }",
        ),
        (
            "a field of structs in a list from a helper",
            "struct Job { id: Int, value: Any, other: Any }
            fn jobs(count: Int, value: Any) -> List<Job> {
                if count > 0 {
                    [Job { id: count, value, other: nil }, ...jobs(count - 1, value)]
                } else {
                    []
                }
            }
            fn hash_all(jobs: List<Job>) -> List<Bytes32> {
                if jobs is nil { [] } else { [hash(jobs.first.value), ...hash_all(jobs.rest)] }
            }
            export fn puzzle(x: Int) -> List<Bytes32> { hash_all(jobs(x, puzzle)) }",
        ),
        (
            "one of the items of a list from a helper",
            "fn repeat(count: Int, value: Any) -> List<Any> {
                if count > 0 { [value, ...repeat(count - 1, value)] } else { [] }
            }
            export fn puzzle(x: Int) -> Bytes32 {
                hash(unchecked_cast::<(Any, (Any, List<Any>))>(repeat(x, puzzle)).rest.first)
            }",
        ),
        (
            "a variant with a type that spells out every value, next to one with a function",
            "type Tree = Bytes | (Tree, Tree);
            enum Action { Hash { value: Tree }, Run { value: fn(x: Int) -> Bytes32 } }
            fn run(action: Action) -> Bytes32 {
                match action { Action::Hash { value } => hash(value), Action::Run { value } => value(1) }
            }
            export fn puzzle(x: Int) -> Bytes32 {
                run(if x > 5 {
                    Action::Run { value: puzzle }
                } else {
                    Action::Hash { value: puzzle as Any as Tree }
                })
            }",
        ),
        (
            "a variant with a cast that isn't checked, next to one with a function",
            "enum Action { Hash { value: Int }, Run { value: fn(x: Int) -> Bytes32 } }
            fn run(action: Action) -> Bytes32 {
                match action { Action::Hash { value } => hash(value), Action::Run { value } => value(1) }
            }
            export fn puzzle(x: Int) -> Bytes32 {
                run(Action::Hash { value: unchecked_cast::<Int>(puzzle) })
            }",
        ),
        (
            "a list from a helper in a value that was checked",
            "fn repeat(count: Int, value: Any) -> List<Any> {
                if count > 0 { [value, ...repeat(count - 1, value)] } else { [] }
            }
            export fn puzzle(x: Int) -> Bytes32 {
                let value: Any = (x, repeat(x, puzzle));
                if value is Bytes { return hash(value); }
                hash(value.rest)
            }",
        ),
        (
            "a guard on a list from a helper in a value that was checked",
            "fn repeat(count: Int, value: Any) -> List<Any> {
                if count > 0 { [value, ...repeat(count - 1, value)] } else { [] }
            }
            export fn puzzle(x: Int) -> Bool {
                let value: Any = (x, repeat(x, puzzle));
                if value is Bytes { return false; }
                let list = value.rest;
                if list is Bytes { return true; }
                list.first is Bytes
            }",
        ),
        (
            "a value in the solution that's checked and then cast to a function",
            "export fn puzzle(run: Any) -> Bytes32 {
                if run is Bytes { return hash(run); }
                unchecked_cast::<fn(value: Any) -> Bytes32>(run)(puzzle)
            }",
        ),
        (
            "a part of a value in the solution that's matched and then cast to a function",
            "enum Solution { Delegate { run: Any, solution: Any }, Spend { amount: Int } }
            export fn puzzle(solution: Solution) -> Bytes32 {
                match solution {
                    Solution::Delegate { run, solution: _ } if !(run is Bytes) => {
                        unchecked_cast::<fn(value: Any) -> Bytes32>(run)(puzzle)
                    }
                    _ => hash(nil),
                }
            }",
        ),
        (
            "a value in the solution whose type spells out every value",
            "type Tree = Bytes | (Tree, Tree);
            export fn puzzle(run: Tree) -> Bytes32 {
                unchecked_cast::<fn(value: Any) -> Bytes32>(run)(puzzle)
            }",
        ),
        (
            "a field of an enum variant in the solution that's cast to a function",
            "type Puzzle = fn(action: Action) -> Any;
            enum Action { Call { f: Any }, Run { f: fn(puzzle: Puzzle) -> Int } }
            export fn puzzle(action: Action) -> Any {
                match action {
                    Action::Call { f } => unchecked_cast::<fn(value: Any) -> Int>(f)(puzzle),
                    Action::Run { f } => f(puzzle),
                }
            }",
        ),
        (
            "a cast to a type that doesn't have the function",
            "type Puzzle = fn(x: Int) -> Bytes32;
            export fn puzzle(x: Int) -> Bytes32 {
                let value: (Int, Puzzle) | Int = if x > 0 { (x, puzzle) } else { x };
                let pair = unchecked_cast::<(Int, Int)>(value);
                hash(pair.rest)
            }",
        ),
        (
            "a field of the variant that's matched, next to others that aren't hashed",
            "enum Action { Hash { value: Any }, Run { f: fn(x: Int) -> Int } }
            fn run(action: Action, x: Int) -> Int {
                match action { Action::Hash { value } => hash(value).length, Action::Run { f } => f(x) }
            }
            export fn puzzle(x: Int) -> Int { run(Action::Hash { value: puzzle }, x) }",
        ),
        (
            "a function that's somewhere in a value in the solution",
            "type Hash = fn(value: Any) -> Bytes32;
            type Run = fn(x: Int, run: Either) -> Bytes32;
            type Either = (fn(run: Run) -> Bytes32) | (Int, Hash);
            fn repeat(count: Int, value: Any) -> List<Any> {
                if count > 0 { [value, ...repeat(count - 1, value)] } else { [] }
            }
            export fn puzzle(x: Int, run: Either) -> Bytes32 {
                let values = repeat(x, run);
                if values is nil { return hash(nil); }
                let (_, hash_value) = unchecked_cast::<(Int, Hash)>(values.first);
                hash_value(puzzle)
            }",
        ),
        (
            "a value that a loop captures",
            "fn each(values: List<Int>, f: Any) -> List<Bytes32> { for v in values { hash((v, f)) } }
            export fn puzzle(x: Int) -> List<Bytes32> { each([x], puzzle) }",
        ),
        (
            "a value that a loop in a loop captures",
            "fn each(values: List<Int>, f: Any) -> List<List<Bytes32>> {
                for v in values { for w in values { hash((v + w, f)) } }
            }
            export fn puzzle(x: Int) -> List<List<Bytes32>> { each([x], puzzle) }",
        ),
        (
            "a value that a lambda in a loop captures",
            "fn call(f: fn() -> Bytes32) -> Bytes32 { f() }
            fn each(values: List<Int>, f: Any) -> List<Bytes32> {
                for v in values { call(fn() => hash((v, f))) }
            }
            export fn puzzle(x: Int) -> List<Bytes32> { each([x], puzzle) }",
        ),
        (
            "a debug statement, if it's a part of its own program",
            "fn apply(f: fn(x: Int) -> Int, x: Int) -> Int { f(x) }
            export fn puzzle(x: Int) -> Int {
                debug hash(puzzle);
                if x > 0 { apply(puzzle, x - 1) } else { 0 }
            }",
        ),
        (
            "the message of an assert in a helper",
            "fn apply(f: fn(x: Int) -> Int, x: Int) -> Int { assert x > 0, hash(f); f(x) }
            export fn puzzle(x: Int) -> Int { if x > 0 { apply(puzzle, x - 1) } else { 0 } }",
        ),
        (
            "a helper that's also given what isn't hashed",
            "fn check(value: Any, is_hashed: Bool) -> Bytes32 {
                if is_hashed { hash(value) } else { hash(nil) }
            }
            export fn puzzle(x: Int) -> Bytes32 { hash([check(x, false), check(puzzle, x > 0)]) }",
        ),
        (
            "a value that a lambda captures",
            "fn hash_later(value: Any) -> fn() -> Bytes32 { fn() => hash(value) }
            fn run(f: fn() -> Bytes32) -> Bytes32 { f() }
            export fn puzzle(x: Int) -> Bytes32 { hash([run(hash_later(x)), run(hash_later(puzzle))]) }",
        ),
        (
            "a function in the solution of a puzzle that's only hashed",
            "fn puzzle(run: fn(value: Any) -> Bytes32) -> Bytes32 { run(puzzle) }
            export fn main() -> Bytes32 { hash(puzzle) }",
        ),
        (
            "a function in the solution of a hashed puzzle that uses it as a value",
            "fn puzzle(run: fn(value: Any) -> Bytes32) -> Bytes32 { run(puzzle) }
            fn outer(run: fn(value: Any) -> Bytes32) -> Bytes32 { run(puzzle) }
            export fn main() -> Bytes32 { hash(outer) }",
        ),
        (
            "a function in the solution of a hashed puzzle that calls it",
            "fn puzzle(run: fn(value: Any) -> Bytes32) -> Bytes32 { run(puzzle) }
            fn outer(run: fn(value: Any) -> Bytes32) -> Bytes32 { puzzle(run) }
            export fn main() -> Bytes32 { hash(outer) }",
        ),
        (
            "an item of a list in reverse",
            "struct Job { run: fn(x: Int) -> Int, data: Any }
            fn reverse(jobs: List<Job>, reversed: List<Job>) -> List<Job> {
                if jobs is nil { reversed } else { reverse(jobs.rest, [jobs.first, ...reversed]) }
            }
            fn run_all(jobs: List<Job>, x: Int) -> Int {
                if jobs is nil { return 0; }
                jobs.first.run(x) + hash(jobs.first.run).length + run_all(jobs.rest, x)
            }
            export fn puzzle(x: Int) -> Int {
                run_all(reverse([Job { run: puzzle, data: x }], []), x - 1)
            }",
        ),
        (
            "one of two fields with the function in the items of a list",
            "type Run = fn(x: Int) -> Int;
            struct Task { on_success: Run, data: Any, on_failure: Run }
            fn repeat(count: Int, run: Run) -> List<Task> {
                if count <= 0 { return []; }
                [Task { on_success: run, data: count, on_failure: run }, ...repeat(count - 1, run)]
            }
            export fn puzzle(x: Int) -> Int {
                for task in repeat(x, puzzle) fold total = 0 {
                    total + task.on_success(0) + hash(task.on_failure).length
                }
            }",
        ),
    ] {
        let errors = program_value_errors(source);
        let references = errors.len();
        assert_eq!(errors, vec!["puzzle"; references.max(1)], "{description}");
    }
}

#[test]
fn functions_that_expose_each_other_are_errors() {
    let source = "
export fn ping(n: Int) -> Bytes32 {
    if n > 0 { hash(pong) } else { hash(n) }
}

export fn pong(n: Int) -> Bytes32 {
    if n > 0 { hash(ping) } else { hash(n) }
}

export fn both() -> Bytes32 {
    hash([ping, pong])
}
";

    // The hashes in `both` are only wrong because of the other two, so they aren't reported too
    assert_eq!(program_value_errors(source), ["pong", "ping"]);

    // A function in the solution of a puzzle that's only hashed can hash them too
    let source = "
fn ping(run: fn(value: Any) -> Bytes32) -> Bytes32 { run(pong) }
fn pong(run: fn(value: Any) -> Bytes32) -> Bytes32 { run(ping) }
fn outer(run: fn(value: Any) -> Bytes32) -> Bytes32 { ping(run) }
export fn main() -> Bytes32 { hash(outer) }
";

    assert_eq!(
        program_value_errors(source),
        ["pong and ping", "ping and pong"]
    );
}

#[test]
fn each_reference_is_reported_once() {
    // `helper` is in the programs of both functions, and `both` is called from two places
    let source = "
fn helper() -> Bytes32 {
    hash([puzzle, puzzle, other])
}

export fn puzzle(x: Int) -> Bytes32 {
    if x > 0 { helper() } else { hash(helper()) }
}

export fn other(x: Int) -> Bytes32 {
    if x > 0 { helper() } else { sha256(helper()) }
}
";

    assert_eq!(program_value_errors(source), ["puzzle", "puzzle", "other"]);
}

/// `even` and `odd` only call each other, but as values, so they're closures wherever they're used.
const EVEN_AND_ODD: &str = "
fn call(f: fn(n: Int) -> Bool, n: Int) -> Bool {
    f(n)
}

export fn even(n: Int) -> Bool {
    if n == 0 { true } else { call(odd, n - 1) }
}

export fn odd(n: Int) -> Bool {
    if n == 0 { false } else { call(even, n - 1) }
}
";

#[test]
fn function_with_no_program_of_its_own_cannot_be_exposed() {
    for source in [
        "export fn main() -> Bytes32 { hash(even) }",
        "const main: Bytes32 = hash(even);",
        "export const HASH: Bytes32 = hash(even);",
        "export fn main() -> Bytes32 { const { hash(even) } }",
        "const EVEN: fn(n: Int) -> Bool = even; export fn main() -> Bytes32 { hash(EVEN) }",
        "inline const EVEN: fn(n: Int) -> Bool = even; export fn main() -> Bytes32 { hash(EVEN) }",
    ] {
        assert_eq!(
            program_value_errors(&format!("{EVEN_AND_ODD}{source}")),
            ["even and odd"],
            "{source}"
        );
    }
}

/// A function's value is its own program outside of it, including where the function returned it.
#[test]
fn value_returned_from_a_call_by_name_is_the_program() {
    let source = format!(
        "{TREE_HASH}
export fn puzzle(x: Int) -> (Int, Any) {{ (x, puzzle) }}
export fn returned() -> Bytes32 {{ hash(puzzle(1).rest) }}
export fn direct() -> Bytes32 {{ hash(puzzle) }}
"
    );
    let expected = build_hash(&source, CompilerOptions::default(), "puzzle");

    for name in ["returned", "direct"] {
        assert_eq!(
            output(&source, CompilerOptions::default(), name, "()"),
            expected,
            "{name}"
        );
    }
}

/// None of these use the value of a function where it's something other than its own program, or
/// they only call it.
#[test]
fn functions_that_do_not_expose_their_own_program_are_fine() {
    for (description, source) in [
        (
            "a function that's recursive, and hashed by another",
            "fn count(x: Int) -> Int { if x > 0 { count(x - 1) + 1 } else { 0 } }
            export fn main() -> Bytes32 { hash(count) }",
        ),
        (
            "a function that passes itself on to be called",
            "fn apply(f: fn(x: Int) -> Int, x: Int) -> Int { f(x) }
            fn twice(f: fn(x: Int) -> Int, x: Int) -> Int { let g = f; apply(g, apply(f, x)) }
            fn count(x: Int) -> Int { if x > 0 { twice(count, x - 1) } else { 0 } }
            export fn main() -> Bytes32 { hash(count) }",
        ),
        (
            "a callback that's passed on recursively",
            "fn sum(values: List<Int>, f: fn(x: Int) -> Int) -> Int {
                if values is nil { 0 } else { f(values.first) + sum(values.rest, f) }
            }
            export fn count(x: Int) -> Int { if x > 0 { sum([x - 1, x - 2], count) } else { 1 } }",
        ),
        (
            "a lambda that calls it",
            "fn apply(f: fn(x: Int) -> Int, x: Int) -> Int { f(x) }
            export fn count(x: Int) -> Int {
                if x > 0 { apply(fn(y) => count(y - 1), x) } else { 1 }
            }",
        ),
        (
            "a callback that takes any value",
            "fn count(x: Int, next: fn(f: Any, x: Int) -> Int) -> Int {
                if x > 0 { next(count, x - 1) } else { 0 }
            }
            fn step(f: Any, x: Int) -> Int { x }
            export fn main(x: Int) -> Int { count(x, step) }",
        ),
        (
            "choosing which function to call",
            "fn other(x: Int) -> Int { x }
            export fn count(x: Int) -> Int {
                let f: fn(x: Int) -> Int = if x > 5 { count } else { other };
                if x > 0 { f(x - 1) } else { 1 }
            }",
        ),
        (
            "a helper that returns another of its arguments",
            "fn first(a: Any, b: Any) -> Any { a }
            fn apply(f: fn(x: Int) -> Bytes32, x: Int) -> Bytes32 { f(x) }
            export fn main(x: Int) -> Bytes32 {
                if x > 0 { apply(main, x - 1) } else { hash(first(x, main)) }
            }",
        ),
        (
            "a cast of the function, and another of what's hashed",
            "fn apply(f: fn(x: Int) -> Int, x: Int) -> Int { f(x) }
            export fn main(x: Int, extra: Any) -> Int {
                let f = unchecked_cast::<fn(x: Int) -> Int>(main);
                if x > 0 { apply(f, x) } else { sha256(unchecked_cast::<Bytes>(extra)).length }
            }",
        ),
        (
            "a helper that returns its argument, for the function and what's hashed",
            "fn id(value: Any) -> Any { value }
            fn apply(f: Any, x: Int) -> Int { unchecked_cast::<fn(x: Int) -> Int>(f)(x) }
            export fn main(x: Int, extra: Any) -> Int {
                if x > 0 { apply(id(main), x) } else { hash(id(extra)).length }
            }",
        ),
        (
            "what's next to a function in a struct",
            "struct Job { run: fn(x: Int, solution: Any) -> Int, solution: Any }
            fn exec(job: Job, x: Int) -> Int {
                let run = job.run;
                if hash(job.solution).length == 0 { 0 } else { run(x, job.solution) }
            }
            export fn puzzle(x: Int, solution: Any) -> Int {
                if x > 0 { exec(Job { run: puzzle, solution }, x - 1) } else { 7 }
            }",
        ),
        (
            "a list of names and functions that's built by recursion",
            "fn repeat(count: Int, f: fn(x: Int) -> Int) -> List<(Int, fn(x: Int) -> Int)> {
                if count > 0 { [(count, f), ...repeat(count - 1, f)] } else { [] }
            }
            fn total(items: List<(Int, fn(x: Int) -> Int)>) -> Int {
                if items is nil { 0 } else { items.first.first + total(items.rest) }
            }
            export fn puzzle(x: Int) -> Int { total(repeat(x, puzzle)) }",
        ),
        (
            "a guard that doesn't check the function in a pair",
            "export fn puzzle(x: Int) -> Int {
                let pair: (Int | nil, Any) = (if x > 0 { x } else { nil }, puzzle);
                if pair is (nil, Any) { 0 } else { 1 }
            }",
        ),
        (
            "what it returns when it's called by name",
            "export fn puzzle(x: Int) -> (Bytes32, Any) { (hash(x), puzzle) }
            export fn main(x: Int) -> Bytes32 { hash(puzzle(x).rest) }",
        ),
        (
            "a function that's returned to be called",
            "fn get() -> fn(x: Int) -> Int { count }
            export fn count(x: Int) -> Int { if x > 0 { get()(x - 1) + 1 } else { 0 } }",
        ),
        (
            "a function that's in a pair to be called",
            "type Next = fn(x: Int) -> (Int, Next);
            export fn next(x: Int) -> (Int, Next) { (x + 1, next) }
            export fn main() -> Int {
                let (a, f) = next(1);
                let b = f(a);
                if a > 1 && b.first > 2 { a + b.first } else { 0 }
            }",
        ),
        (
            "a list of functions that's checked for its end",
            "fn call_all(functions: List<fn(x: Int) -> Int>, x: Int) -> Int {
                if functions is nil { x } else { call_all(functions.rest, functions.first(x)) }
            }
            export fn count(x: Int) -> Int { if x > 0 { call_all([count], x - 1) } else { 0 } }",
        ),
        (
            "a function that calls what it hashes",
            "fn inner(x: Int) -> Int { x + 1 }
            export fn main() -> (Int, Bytes32) { (inner(1), hash(inner)) }",
        ),
        (
            "a function that hashes one that hashes another",
            "fn a(x: Int) -> Int { x + 1 }
            fn b() -> Bytes32 { hash(a) }
            export fn main() -> Bytes32 { hash([a, b]) }",
        ),
        (
            "a const expression, and constants",
            "fn a(x: Int) -> Int { x + 1 }
            const A: Bytes32 = hash(a);
            inline const B: Bytes32 = const { hash(a) };
            export fn main() -> List<Bytes32> { [A, B, const { hash(a) }, hash(a)] }",
        ),
        (
            "a parameter with the same name",
            "export fn main(main: Int) -> Bytes32 { hash(main) }",
        ),
        (
            "a test that hashes the function it calls",
            "export fn puzzle(x: Int) -> Int { x + 1 }
            test fn hashes() { assert puzzle(1) == 2; assert hash(puzzle).length == 32; }",
        ),
        (
            "a helper that returns part of its argument, for the function and what's hashed",
            "fn second(pair: (Any, Any)) -> Any { let value = pair.rest; value }
            fn apply(f: Any, x: Int) -> Int { unchecked_cast::<fn(x: Int) -> Int>(f)(x) }
            export fn main(x: Int) -> Int {
                if x > 0 { apply(second((x, main)), x) } else { hash(second((x, x))).length }
            }",
        ),
        (
            "a helper that goes through a list, for the function and what's hashed",
            "fn map<T, U>(list: List<T>, f: fn(item: T) -> U) -> List<U> {
                if list is nil { return nil; }
                [f(list.first), ...map(list.rest, f)]
            }
            export fn main(x: Int, data: List<Any>) -> List<Any> {
                if x > 0 {
                    map([main, main], fn(f) => f(x - 1, data))
                } else {
                    map(data, fn(item) => hash(item))
                }
            }",
        ),
        (
            "a helper that calls a function with a value, for the function and what's hashed",
            "fn call<T, U>(f: fn(value: T) -> U, value: T) -> U { f(value) }
            fn run(f: fn(x: Int) -> Int) -> Int { f(1) }
            export fn main(x: Int) -> Int {
                if x > 0 { call(run, main) } else { call(hash, x).length }
            }",
        ),
        (
            "a list that's built by recursion, for the function and what's hashed",
            "fn repeat(count: Int, value: Any) -> List<Any> {
                if count > 0 { [value, ...repeat(count - 1, value)] } else { [] }
            }
            fn call_first(functions: List<Any>, x: Int) -> Int {
                if functions is nil { x } else { unchecked_cast::<fn(x: Int) -> Int>(functions.first)(x) }
            }
            export fn main(x: Int) -> Int {
                if x > 0 { call_first(repeat(x, main), x - 1) } else { hash(repeat(x, x)).length }
            }",
        ),
        (
            "a lambda that captures the function, and another that captures what's hashed",
            "fn wrap<T>(value: T) -> fn() -> T { fn() => value }
            fn apply(f: fn(x: Int) -> Int, x: Int) -> Int { f(x) }
            export fn main(x: Int) -> Int {
                if x > 0 { apply(wrap(main)(), x - 1) } else { hash(wrap(x)()).length }
            }",
        ),
        (
            "a loop over the function, and another over what's hashed",
            "export fn main(x: Int) -> List<Any> {
                if x > 0 { for f in [main] { f(x - 1) } } else { for y in [x] { hash(y) } }
            }",
        ),
        (
            "a function in the solution that says so, and that a generic helper calls",
            "struct Solution { run: fn(solution: Next) -> Int }
            struct Next { puzzle: fn(solution: Solution) -> Int }
            fn apply<T>(f: fn(value: T) -> Int, value: T) -> Int { f(value) }
            export fn puzzle(solution: Solution) -> Int { apply(solution.run, Next { puzzle }) }",
        ),
        (
            "a field that's matched, for a function that could be anywhere in it",
            "enum Action { Run { value: Any, amount: Int }, Skip { amount: Int, value: Any } }
            fn repeat(count: Int, value: Any) -> List<Any> {
                if count > 0 { [value, ...repeat(count - 1, value)] } else { [] }
            }
            fn last(values: List<Any>, value: Any) -> Any {
                if values is nil { value } else { last(values.rest, values.first) }
            }
            fn value_of(action: Action) -> Any {
                match action {
                    Action::Run { value, amount: _ } => value,
                    Action::Skip { value, amount: _ } => value,
                }
            }
            fn amount_of(job: (Int, Action)) -> Int {
                match job.rest { Action::Run => 1, _ => job.first }
            }
            fn last_action(count: Int, action: Action, value: Any) -> Action {
                if count > 0 {
                    last_action(count - 1, Action::Skip { amount: count, value: action }, value)
                } else {
                    action
                }
            }
            export fn main(x: Int) -> Int {
                let value = value_of(Action::Run { value: last(repeat(x, main), nil), amount: x });
                let action = last_action(x, Action::Run { value: main, amount: x }, main);
                if amount_of((x, action)) > 0 {
                    unchecked_cast::<fn(x: Int) -> Int>(value)(x - 1)
                } else {
                    x
                }
            }",
        ),
        (
            "a function in the solution that says it's given a function",
            "type Puzzle = fn(run: fn(puzzle: Puzzle) -> Int) -> Int;
            export fn puzzle(run: fn(puzzle: Puzzle) -> Int) -> Int { run(puzzle) }",
        ),
        (
            "a variant of an enum with the function, where another one has a number",
            "enum Step { Call { run: fn(x: Int) -> Int }, Add { amount: Int } }
            fn exec(step: Step, x: Int) -> Int {
                match step { Step::Call { run } => run(x), Step::Add { amount } => x + amount }
            }
            export fn main(x: Int) -> Int { exec(Step::Call { run: main }, x - 1) }",
        ),
        (
            "a variant of an enum with the function, where another one has a value that's hashed",
            "enum Step { Call { run: fn(x: Int) -> Int }, Hash { value: Any } }
            fn exec(step: Step, x: Int) -> Int {
                if step is Step::Call { step.run(x) } else { hash(step.value).length }
            }
            fn exec_matched(step: Step, x: Int) -> Int {
                match step { Step::Call { run } => run(x), Step::Hash { value } => hash(value).length }
            }
            export fn main(x: Int) -> Int {
                let step = Step::Call { run: main };
                exec(step, x - 1) + exec_matched(step, x - 1)
            }",
        ),
        (
            "a list of structs from a helper, where another field is hashed",
            "type Run = fn(x: Int, data: Any) -> Int;
            struct Job { run: Run, id: Int, data: Any }
            fn jobs(count: Int, run: Run, data: Any) -> List<Job> {
                if count > 0 { [Job { run, id: count, data }, ...jobs(count - 1, run, data)] } else { [] }
            }
            fn run_all(jobs: List<Job>) -> Int {
                if jobs is nil { return 0; }
                let job = jobs.first;
                job.run(job.id, job.data) + hash(job.data).length + run_all(jobs.rest)
            }
            export fn main(x: Int, data: Any) -> Int { run_all(jobs(x, main, data)) }",
        ),
        (
            "a list of enum variants from a loop, where another one has a value that's hashed",
            "enum Step { Call { run: fn(xs: List<Int>, data: Any) -> Int }, Hash { value: Any } }
            fn exec(step: Step, data: Any) -> Int {
                match step { Step::Call { run } => run([], data), Step::Hash { value } => hash(value).length }
            }
            export fn main(xs: List<Int>, data: Any) -> Int {
                let steps = for x in xs {
                    if x > 0 { Step::Call { run: main } as Step } else { Step::Hash { value: data } as Step }
                };
                for step in steps fold total = 0 { total + exec(step, data) }
            }",
        ),
        (
            "a list of pairs with the function and what's hashed",
            "struct Tree { value: Any, children: List<Tree> }
            type Visit = fn(tree: Tree) -> Int;
            fn zip(trees: List<Tree>, f: Visit) -> List<(Tree, Visit)> {
                if trees is nil { nil } else { [(trees.first, f), ...zip(trees.rest, f)] }
            }
            fn visit_all(pairs: List<(Tree, Visit)>) -> Int {
                if pairs is nil { return 0; }
                let (tree, visit) = pairs.first;
                visit(tree) + hash(tree.value).length + visit_all(pairs.rest)
            }
            export fn main(tree: Tree) -> Int { visit_all(zip(tree.children, main)) }",
        ),
        (
            "a struct with the function, next to one that has another constant",
            "struct Call { kind = 1, run: fn(x: Int) -> Int }
            struct Hash { kind = 2, value: Any }
            fn exec(step: Call | Hash, x: Int) -> Int {
                match step { Call { run } => run(x), Hash { value } => hash(value).length }
            }
            export fn main(x: Int) -> Int { exec(Call { run: main }, x - 1) + exec(Hash { value: x }, x) }",
        ),
        (
            "a union with the function in a part that a guard rules out",
            "type Run = fn(x: Int) -> Int;
            fn call(value: (Int, Run) | Int) -> Int {
                if value is Int { return value * 2; }
                let run = value.rest;
                run(value.first)
            }
            export fn main(x: Int) -> Int {
                let value: (Int, Run) | Int = if x > 5 { (x, main) } else { x };
                call(value) + if value is Int { value + 1 } else { value.rest(1) }
            }",
        ),
        (
            "a variant in the solution that says it's given a function, next to one that doesn't",
            "type Puzzle = fn(action: Action) -> Int;
            enum Action { Run { f: fn(puzzle: Puzzle) -> Int }, Check { f: fn(value: Any) -> Int } }
            export fn puzzle(action: Action) -> Int {
                if action is Action::Run { action.f(puzzle) } else { action.f(1) }
            }",
        ),
        (
            "a function in the solution that says it's given a list of functions",
            "type Puzzle = fn(x: Int, run: Run) -> Int;
            type Run = fn(puzzles: List<Puzzle>) -> Int;
            fn repeat(count: Int, value: Puzzle) -> List<Puzzle> {
                if count > 0 { [value, ...repeat(count - 1, value)] } else { [] }
            }
            export fn puzzle(x: Int, run: Run) -> Int { run(repeat(x, puzzle)) }",
        ),
        (
            "a function in the solution that says what it's given returns a function",
            "type Puzzle = fn(run: Run) -> Int;
            type Run = fn(callbacks: (fn() -> Puzzle, fn() -> Puzzle)) -> Int;
            export fn puzzle(run: Run) -> Int { let f = fn(): Puzzle => puzzle; run((f, f)) }",
        ),
        (
            "a list with the function in two fields of each item, next to what's hashed",
            "type Run = fn(xs: List<Int>) -> Int;
            struct Task { on_success: Run, data: Any, on_failure: Run }
            export fn main(xs: List<Int>) -> Int {
                let run: Run = main;
                let tasks = for x in xs { Task { on_success: run, data: x, on_failure: run } };
                for task in tasks fold total = 0 {
                    total + task.on_success([]) + task.on_failure([]) + hash(task.data).length
                }
            }",
        ),
        (
            "a list in reverse, with the function next to what's hashed",
            "struct Job { run: fn(x: Int) -> Int, data: Any }
            fn reverse(jobs: List<Job>, reversed: List<Job>) -> List<Job> {
                if jobs is nil { reversed } else { reverse(jobs.rest, [jobs.first, ...reversed]) }
            }
            fn run_all(jobs: List<Job>, x: Int) -> Int {
                if jobs is nil { return 0; }
                jobs.first.run(x) + hash(jobs.first.data).length + run_all(jobs.rest, x)
            }
            export fn main(x: Int) -> Int {
                run_all(reverse([Job { run: main, data: x }], []), x - 1)
            }",
        ),
        (
            "a list that a helper adds to, with the function next to what's hashed",
            "type Run = fn(x: Int) -> Int;
            fn other(x: Int) -> Int { x }
            fn push(count: Int, items: List<(Run, Any)>) -> List<(Run, Any)> {
                if count > 0 { push(count - 1, [(other, count), ...items]) } else { items }
            }
            fn run_all(items: List<(Run, Any)>) -> Int {
                if items is nil { return 0; }
                let (run, data) = items.first;
                run(1) + hash(data).length + run_all(items.rest)
            }
            export fn main(x: Int) -> Int { run_all(push(x, [(main, x)])) }",
        ),
        (
            "a list in reverse, next to another list that's hashed in reverse",
            "type Run = fn(x: Int, xs: List<Int>) -> Int;
            struct Job { run: Run, count: Int, data: Any }
            fn other(x: Int, xs: List<Int>) -> Int { x }
            fn reverse<T>(items: List<T>, reversed: List<T>) -> List<T> {
                if items is nil { reversed } else { reverse(items.rest, [items.first, ...reversed]) }
            }
            fn run_all(jobs: List<Job>) -> Int {
                if jobs is nil { return 0; }
                jobs.first.run(1, []) + hash(jobs.first.data).length + run_all(jobs.rest)
            }
            export fn main(x: Int, xs: List<Int>) -> Int {
                let jobs = for y in xs { Job { run: other, count: y, data: y } };
                let all: List<Job> = [Job { run: main, count: x, data: x }, ...jobs];
                run_all(reverse(all, [])) + hash(reverse(xs, [])).length
            }",
        ),
        (
            "a few items that have the function in many fields, next to what's hashed",
            "type Run = fn(x: Int) -> Int;
            struct Table { a: Run, b: Run, c: Run, d: Run, e: Run, f: Run, data: Any }
            fn run_all(tables: List<Table>) -> Int {
                if tables is nil { return 0; }
                let table = tables.first;
                table.a(1) + table.f(2) + hash(table.data).length + run_all(tables.rest)
            }
            export fn main(x: Int) -> Int {
                let run: Run = main;
                run_all([
                    Table { a: run, b: run, c: run, d: run, e: run, f: run, data: 1 },
                    Table { a: run, b: run, c: run, d: run, e: run, f: run, data: x },
                    Table { a: run, b: run, c: run, d: run, e: run, f: run, data: (x, x) },
                ])
            }",
        ),
        (
            "an interpreter that can call the function or hash data",
            "type Run = fn(x: Int, data: Any) -> Int;
            enum Op { Push { value: Any }, Call { run: Run, x: Int }, Hash {}, Jump { ops: List<Op> } }
            struct Vm { stack: List<Any>, ops: List<Op>, frames: List<List<Op>>, total: Int }
            fn exec(vm: Vm, fuel: Int) -> Int {
                let stack = vm.stack;
                let ops = vm.ops;
                let frames = vm.frames;
                let total = vm.total;
                if fuel <= 0 { return total; }
                if ops is nil {
                    if frames is nil { return total; }
                    return exec(Vm { stack, ops: frames.first, frames: frames.rest, total }, fuel - 1);
                }
                let rest = ops.rest;
                let next = match ops.first {
                    Op::Push { value } => Vm { stack: [value, ...stack], ops: rest, frames, total },
                    Op::Call { run, x } => Vm { stack, ops: rest, frames, total: total + run(x, 1) },
                    Op::Hash => {
                        assert !(stack is nil);
                        Vm { stack: [hash(stack.first), ...stack.rest], ops: rest, frames, total }
                    },
                    Op::Jump { ops: target } => {
                        Vm { stack, ops: target, frames: [rest, ...frames], total }
                    },
                };
                exec(next, fuel - 1)
            }
            export fn main(x: Int, data: Any) -> Int {
                let ops = [
                    Op::Push { value: data },
                    Op::Hash {},
                    Op::Call { run: main, x },
                    Op::Jump { ops: [Op::Call { run: main, x: 1 }] },
                ];
                exec(Vm { stack: nil, ops, frames: nil, total: 0 }, x)
            }",
        ),
        (
            "a struct with the function next to a list of them",
            "type Run = fn(x: Int) -> Int;
            struct Task { run: Run, on_done: Run, on_fail: Run, data: Any }
            struct State { waiting: List<Task>, current: Task }
            fn step(state: State) -> Int {
                let current = state.current;
                let waiting = state.waiting;
                let total = current.run(1) + current.on_done(2) + hash(current.data).length;
                if waiting is nil { return total; }
                total + step(State { waiting: waiting.rest, current: waiting.first })
            }
            export fn main(x: Int) -> Int {
                let run: Run = main;
                let task = Task { run, on_done: run, on_fail: run, data: x };
                step(State { waiting: [task, task, task, task, task], current: task })
            }",
        ),
        (
            "a list at the end of a struct, after what's hashed",
            "type Run = fn(x: Int) -> Int;
            struct State { data: Any, ...done: List<Run> }
            fn step(state: State, waiting: List<Run>) -> Int {
                if waiting is nil { return hash(state.data).length; }
                let run = waiting.first;
                run(1) + step(State { data: state.data, done: [run, ...state.done] }, waiting.rest)
            }
            export fn main(x: Int) -> Int { step(State { data: x, done: [] }, [main]) }",
        ),
        (
            "a function in the solution of a puzzle that's only hashed, which says it's given one",
            "type Puzzle = fn(run: Run) -> Int;
            type Run = fn(puzzle: Puzzle) -> Int;
            fn inner(run: Run) -> Int { run(inner) }
            export fn main() -> Bytes32 { hash(inner) }",
        ),
        (
            "a function that isn't hashed, and is only given another function that calls it",
            "type Visit = fn(run: fn(value: Any) -> Int, x: Int) -> Int;
            fn visit(run: fn(value: Any) -> Int, x: Int) -> Int {
                if x > 0 { run(visit) } else { 0 }
            }
            fn count(value: Any) -> Int { 1 }
            fn apply(f: Visit) -> Int { f(count, 1) }
            export fn main() -> Int { apply(visit) }",
        ),
        (
            "several lists in a struct that have the function, next to what's hashed",
            "type Run = fn(x: Int) -> Int;
            struct Task { run: Run, on_done: Run, on_fail: Run, data: Any }
            struct State { waiting: List<Task>, running: List<Task>, done: List<Task>, fuel: Int }
            fn step(state: State) -> Int { hash(state.fuel).length }
            export fn main(x: Int) -> Int {
                let run: Run = main;
                let task = Task { run, on_done: run, on_fail: run, data: x };
                step(State {
                    waiting: [task, task],
                    running: [task, task],
                    done: [task, task],
                    fuel: x,
                })
            }",
        ),
        (
            "code that isn't built",
            "export fn puzzle(x: Int) -> Int { debug hash(puzzle); assert x > 0, hash(puzzle); x }",
        ),
    ] {
        assert_eq!(
            program_value_errors(source),
            Vec::<String>::new(),
            "{description}"
        );
    }
}

/// A `debug` statement is only lowered in a debug build, and the programs of functions used as
/// values are release builds, so a reference in one doesn't make the functions refer to each
/// other's programs.
#[test]
fn reference_in_a_debug_statement_is_not_a_cycle() {
    let source = format!(
        "{TREE_HASH}{INLINED_DIFFERENTLY}
export fn first() -> Bytes32 {{
    hash(second)
}}

export fn second() -> Int {{
    debug hash(first);
    1
}}

export fn first_hash() -> Bytes32 {{
    const {{ hash(first) }}
}}

export fn runtime_hash() -> Bytes32 {{
    hash(first)
}}
"
    );

    let expected = build_hash(&source, CompilerOptions::default(), "first");

    for options in [CompilerOptions::default(), CompilerOptions::debug()] {
        for name in ["first_hash", "runtime_hash"] {
            assert_eq!(
                output(&source, options, name, "()"),
                expected,
                "{name} ({options:?})"
            );
        }
    }
}

/// A function's own program doesn't have what's only in a debug build of it, so it's still that
/// program there.
#[test]
fn function_that_hashes_itself_in_a_debug_build_is_the_release_build() {
    let source = format!(
        "{TREE_HASH}
fn fail(x: Int) {{
    assert x > 0, hash(puzzle);
}}

export fn puzzle(x: Int) -> Int {{
    fail(x);
    x * 2
}}
"
    );
    let expected = build_hash(&source, CompilerOptions::default(), "puzzle");

    let mut compiled = compile_with_options(&source, CompilerOptions::debug());
    compiled.assert_no_errors();
    let mut allocator = Allocator::new();
    let program = export(&mut compiled, &mut allocator, "puzzle");

    assert_eq!(
        run_with_solution(&mut allocator, program, "(4)"),
        Ok("8".to_string())
    );
    assert_eq!(
        run_with_solution(&mut allocator, program, "(0)"),
        Err(format!(
            "(\"assertion failed at main.rue:11:5\" {expected})"
        ))
    );
}

/// Only so many calls of a function are told apart, but none of them are left out.
#[test]
fn functions_with_many_calls_are_followed() {
    use std::fmt::Write;

    // Each function calls the next one with its argument in either part of a pair. Only the last of
    // the calls has it where it's hashed, which is after far more than can be told apart
    let mut nested = String::new();
    for index in 0..16 {
        let next = index + 1;
        writeln!(
            nested,
            "fn wrap{index}(x: Int, value: Any) -> Any {{
                if x > {index} {{ wrap{next}(x, (value, x)) }} else {{ wrap{next}(x, (x, value)) }}
            }}"
        )
        .unwrap();
    }

    let puzzle = "export fn puzzle(x: Int) -> Any { wrap0(x, puzzle) }";
    let last = "fn wrap16(x: Int, value: Any) -> Any";
    let (ty, rest) = (
        "(Any, ".repeat(16) + "Any" + &")".repeat(16),
        ".rest".repeat(16),
    );
    assert_eq!(
        program_value_errors(&format!(
            "{nested}{last} {{ hash(unchecked_cast::<{ty}>(value){rest}) }}{puzzle}"
        )),
        ["puzzle"]
    );
    assert!(program_value_errors(&format!("{nested}{last} {{ [x, value] }}{puzzle}")).is_empty());

    // Fewer of them are told apart for a function that makes lambdas, which still capture what the
    // last one is given
    let source = "
fn hash_later(value: Any, x: Int) -> Bytes32 {
    let hash_with = fn(other: Any) => {
        let hash_value = fn(y: Int) => if y > 5 { hash((y, value)) } else { hash(value) };
        if hash(other) == hash(nil) { hash_value(9) } else { hash_value(x) }
    };
    [hash_with(a), hash_with(b), hash_with(c), hash_with((a, b)), hash_with((b, a))];
    hash_with((a, c))
}
fn a(x: Int) -> Int { x + 1 }
fn b(x: Int) -> Int { x + 2 }
fn c(x: Int) -> Int { x + 3 }
export fn puzzle(x: Int) -> List<Bytes32> {
    [hash_later(a, x), hash_later(b, x), hash_later(c, x), hash_later(puzzle, x)]
}
";
    assert_eq!(program_value_errors(source), ["puzzle"]);

    // Each time the lambda is made, it captures a part of a pair, which hasn't been bound yet when
    // it's added to the merged call
    let mut later = "fn later(p: (Any, Any)) -> Any {
        let (a, b) = p;
        let hash_later = fn(x: Any) => { let f = fn(y: Any) => y; [f, hash(a)] };
        [a, b, hash_later(f0), hash_later(f1)]
    }
    export fn main(x: Int) -> List<Any> { ["
        .to_string();
    for index in 0..6 {
        write!(later, "later((f{index}, x)), ").unwrap();
    }
    later += "later((main, x))] }";
    for index in 0..6 {
        writeln!(later, "fn f{index}(x: Int) -> Int {{ x + {index} }}").unwrap();
    }
    assert_eq!(program_value_errors(&later), ["main"]);

    // A list builder that's called with many functions in the same program, where only the list with
    // the last of them is hashed
    let mut many = "fn repeat(count: Int, value: Any) -> List<Any> {
        if count > 0 { [value, ...repeat(count - 1, value)] } else { [] }
    }
    export fn last(x: Int) -> (List<List<Any>>, Bytes32) { (all(x), hash(repeat(x, last))) }"
        .to_string();
    let mut calls = String::new();
    for index in 0..300 {
        writeln!(many, "fn f{index}(x: Int) -> Int {{ x + {index} }}").unwrap();
        write!(calls, "repeat(x, f{index}), ").unwrap();
    }
    writeln!(many, "fn all(x: Int) -> List<List<Any>> {{ [{calls}] }}").unwrap();
    assert_eq!(program_value_errors(&many), ["last"]);

    // Lambdas that capture each other in so many ways that none of the calls are told apart
    let mut lambdas = "type F = fn(value: Any) -> Any;".to_string();
    for index in 0..8 {
        let (next, other) = ((index + 1) % 8, (index + 3) % 8);
        writeln!(
            lambdas,
            "fn wrap{index}(x: Int, f: F) -> F {{
                if x == 0 {{ return f; }}
                if x > 9 {{ return wrap{next}(x - 1, fn(value) => f((x, f(value)))); }}
                wrap{other}(x - 1, fn(value) => (f(value), f))
            }}"
        )
        .unwrap();
    }
    lambdas +=
        "export fn main(x: Int) -> Bytes32 { hash(wrap0(x, fn(value) => (value, main))(x)) }";
    assert_eq!(program_value_errors(&lambdas), ["main"]);
}

/// A function that's used as a value more than once is in the program once, like a constant
/// that's referenced more than once.
#[test]
fn function_used_as_a_value_more_than_once_is_bound_once() {
    let source = "
fn big(x: Int) -> Int {
    x * x * x + x * 3 + x * 7 + 11 + x * 13 + x * 17 + x * 19 + x * 23 + x * 29
}

fn apply(f: fn(x: Int) -> Int, x: Int) -> Int {
    f(x)
}

export fn main(x: Int) -> Int {
    apply(big, x) + apply(big, x + 1) + apply(big, x + 2) + apply(big, x * 5)
}
";

    for options in [CompilerOptions::default(), CompilerOptions::debug()] {
        let mut compiled = compile_with_options(source, options);
        compiled.assert_no_errors();
        let mut allocator = Allocator::new();
        let program = export(&mut compiled, &mut allocator, "main");
        let disassembled = rue_clvm::disassemble_program(&allocator, program);

        assert_eq!(
            disassembled.matches("(q . 29)").count(),
            1,
            "{disassembled}"
        );
        assert_eq!(
            run_with_solution(&mut allocator, program, "(1)").unwrap(),
            "1426",
            "{options:?}"
        );
    }
}

/// The const expressions in a function that's used as a value in another const expression are
/// evaluated first, wherever they're declared, since the function's program is compiled with
/// their values.
#[test]
fn const_expressions_in_a_function_value_are_evaluated_first() {
    let source = format!(
        "{TREE_HASH}
export fn const_hash() -> Bytes32 {{
    const {{ hash(puzzle) }}
}}

export fn puzzle(x: Int) -> Int {{
    x + const {{ hash(42) }}.length
}}
"
    );

    assert_eq!(
        output(&source, CompilerOptions::default(), "const_hash", "()"),
        build_hash(&source, CompilerOptions::default(), "puzzle")
    );
}

#[test]
fn function_that_hashes_itself_in_a_const_expression_is_an_error() {
    let source = format!(
        "{TREE_HASH}
export fn puzzle() -> Bytes32 {{
    const {{ hash(puzzle) }}
}}
"
    );

    let compiled = compile_with_options(&source, CompilerOptions::default());

    let errors: Vec<_> = compiled
        .diagnostics
        .iter()
        .filter(|diagnostic| diagnostic.severity == DiagnosticSeverity::Error)
        .collect();

    assert!(
        matches!(
            errors.as_slice(),
            [diagnostic] if matches!(diagnostic.kind, DiagnosticKind::RecursiveConstExpr)
        ),
        "{:?}",
        compiled.errors()
    );
}
