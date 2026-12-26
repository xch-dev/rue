//! Narrowing: the type a value has at each place it's used, after type guards in conditions,
//! early returns and assertions.

use std::fmt::Write;

use rue_types::count_steps;

use crate::test_utils::compile;

/// Compiles a function `main` with the given parameters, return type and body, and returns the
/// type of each reference to `x` in it.
fn x_types(parameters: &str, return_type: &str, body: &str) -> Vec<String> {
    let mut compiled = compile(&format!(
        "fn main({parameters}) -> {return_type} {{\n{body}\n}}\n"
    ));
    compiled.assert_no_errors();
    compiled.reference_types("main", "x")
}

#[test]
fn if_else_narrows_each_branch() {
    assert_eq!(
        x_types(
            "x: Int | (Int, Int)",
            "Int",
            "if x is Int { x } else { x.first }",
        ),
        ["`x`: Int | (Int, Int)", "`x`: Int", "`x`: (Int, Int)"]
    );
}

#[test]
fn narrowing_ends_with_the_if_expression() {
    assert_eq!(
        x_types(
            "x: Int | (Int, Int)",
            "Int | (Int, Int)",
            "let y = if x is Int { x } else { 0 }; x",
        ),
        ["`x`: Int | (Int, Int)", "`x`: Int", "`x`: Int | (Int, Int)"]
    );
}

#[test]
fn early_return_narrows_the_rest_of_the_block() {
    assert_eq!(
        x_types(
            "x: Int | (Int, Int)",
            "Int",
            "if x is (Int, Int) { return x.first; } x",
        ),
        ["`x`: Int | (Int, Int)", "`x`: (Int, Int)", "`x`: Int"]
    );
}

#[test]
fn raise_narrows_the_rest_of_the_block() {
    assert_eq!(
        x_types("x: Bool", "true", "if !(x is true) { raise; } x"),
        ["`x`: Bool", "`x`: true"]
    );
}

#[test]
fn assert_narrows_the_rest_of_the_block() {
    assert_eq!(
        x_types("x: Int | (Int, Int)", "Int", "assert x is Int; x"),
        ["`x`: Int | (Int, Int)", "`x`: Int"]
    );
}

/// Compiles a function `main` with parameters `x` and `y` of type `Int | (Int, Int)` and the
/// given body, and returns the type of each reference to `x` and to `y` in it.
fn xy_types(body: &str) -> (Vec<String>, Vec<String>) {
    let mut compiled = compile(&format!(
        "fn main(x: Int | (Int, Int), y: Int | (Int, Int)) -> Int {{\n{body}\n}}\n"
    ));
    compiled.assert_no_errors();
    (
        compiled.reference_types("main", "x"),
        compiled.reference_types("main", "y"),
    )
}

#[test]
fn and_narrows_both_operands_in_the_then_branch() {
    for condition in ["x is Int && y is Int", "(x is Int) & (y is Int)"] {
        let (x, y) = xy_types(&format!("if {condition} {{ x + y }} else {{ 0 }}"));
        assert_eq!(x, ["`x`: Int | (Int, Int)", "`x`: Int"], "{condition}");
        assert_eq!(y, ["`y`: Int | (Int, Int)", "`y`: Int"], "{condition}");
    }
}

#[test]
fn and_narrows_its_right_operand_by_its_left() {
    assert_eq!(
        x_types("x: Int | (Int, Int)", "Bool", "x is Int && x > 0"),
        ["`x`: Int | (Int, Int)", "`x`: Int"]
    );
}

#[test]
fn and_does_not_narrow_the_else_branch() {
    let mut compiled = compile(
        "
        fn main(x: Int | (Int, Int), y: Int | (Int, Int)) -> Int {
            if x is Int && y is Int {
                0
            } else {
                x
            }
        }
        ",
    );

    // The body's type still includes the pair, so it can't be returned as `Int`
    assert_eq!(
        compiled.errors(),
        ["2:66 UnguardedAssignment(\"Int | (Int, Int)\", \"Int\")"]
    );
    assert_eq!(
        compiled.reference_types("main", "x"),
        ["`x`: Int | (Int, Int)", "`x`: Int | (Int, Int)"]
    );
}

#[test]
fn or_narrows_both_operands_in_the_else_branch() {
    for condition in [
        "x is (Int, Int) || y is (Int, Int)",
        "(x is (Int, Int)) | (y is (Int, Int))",
    ] {
        let (x, y) = xy_types(&format!("if {condition} {{ return 0; }} x + y"));
        assert_eq!(x, ["`x`: Int | (Int, Int)", "`x`: Int"], "{condition}");
        assert_eq!(y, ["`y`: Int | (Int, Int)", "`y`: Int"], "{condition}");
    }
}

#[test]
fn or_narrows_its_right_operand_by_the_negation_of_its_left() {
    assert_eq!(
        x_types("x: Int | (Int, Int)", "Bool", "x is (Int, Int) || x > 0"),
        ["`x`: Int | (Int, Int)", "`x`: Int"]
    );
}

#[test]
fn not_swaps_the_branches() {
    assert_eq!(
        x_types(
            "x: Int | (Int, Int)",
            "Int",
            "if !(x is Int) { x.first } else { x }",
        ),
        ["`x`: Int | (Int, Int)", "`x`: (Int, Int)", "`x`: Int"]
    );
}

#[test]
fn guards_on_a_cast_or_parenthesized_value_narrow_the_value() {
    // A parenthesized reference is recorded with its parentheses
    for (guarded, reference) in [("(x as Any)", "x"), ("((x))", "((x))")] {
        assert_eq!(
            x_types(
                "x: Int | (Int, Int)",
                "Int",
                &format!("if {guarded} is Int {{ x }} else {{ 0 }}"),
            ),
            [
                format!("`{reference}`: Int | (Int, Int)"),
                "`x`: Int".to_string()
            ],
            "{guarded}"
        );
    }
}

#[test]
fn guards_on_a_cast_value_keep_the_semantic_of_the_value() {
    // The length is known, but `x` is still an `Int`, which needs a cast to become `Bytes32`
    assert_eq!(
        x_types(
            "x: Int",
            "Int",
            "if (x as Bytes) is Bytes32 { x + (x as Bytes32 as Int) } else { 0 }",
        ),
        ["`x`: Int", "`x`: Int", "`x`: Int"]
    );

    // A `Bool` checked against `1` is `true`, not the `Int` literal
    assert_eq!(
        x_types("x: Bool", "Bool", "if (x as Int) is 1 { x } else { false }"),
        ["`x`: Bool", "`x`: true"]
    );
}

#[test]
fn negating_a_value_does_not_narrow_it() {
    let mut compiled = compile(
        "
        fn main(x: Bool) -> true {
            if (!x) is false {
                raise;
            }
            x
        }
        ",
    );

    assert_eq!(
        compiled.errors(),
        ["2:34 UnguardedAssignment(\"Bool\", \"true\")"]
    );
    assert_eq!(
        compiled.reference_types("main", "x"),
        ["`x`: Bool", "`x`: Bool"]
    );
}

#[test]
fn narrowing_applies_inside_of_nested_blocks() {
    assert_eq!(
        x_types(
            "x: Int | (Int, Int)",
            "Int",
            "if x is Int { let y = { x + 1 }; y } else { 0 }",
        ),
        ["`x`: Int | (Int, Int)", "`x`: Int"]
    );
}

#[test]
fn guarding_a_pair_field_narrows_the_whole_value() {
    assert_eq!(
        x_types(
            "x: (Int | (Int, Int), Int)",
            "Int",
            "if x.first is Int { x.first + x.rest } else { x.rest }",
        ),
        [
            "`x`: (Int | (Int, Int), Int)",
            "`x`: (Int, Int)",
            "`x`: (Int, Int)",
            "`x`: ((Int, Int), Int)",
        ]
    );
}

#[test]
fn guarding_a_struct_field_narrows_the_whole_value() {
    let mut compiled = compile(
        "
        struct Point {
            x: Int | (Int, Int),
            y: Int,
        }

        fn main(point: Point) -> Int {
            if point.x is Int {
                point.x + point.y
            } else {
                point.x.first
            }
        }
        ",
    );

    compiled.assert_no_errors();
    assert_eq!(
        compiled.reference_types("main", "point"),
        [
            "`point`: Point",
            "`point`: Point { x: Int, y: Int }",
            "`point`: Point { x: Int, y: Int }",
            "`point`: Point { x: (Int, Int), y: Int }",
        ]
    );
}

/// A struct with `count` fields that's narrowed by a guard whose type repeats the rest of the
/// fields in a union at each of them, and then the given body.
fn narrowed_by_nested_unions(count: usize, body: &str) -> String {
    let mut source = String::from("type G0 = nil;\n");

    for i in 1..=count {
        let rest = i - 1;
        writeln!(source, "type G{i} = (Bytes, G{rest}) | (Bytes, G{rest});").unwrap();
    }

    let mut fields = String::new();

    for i in 0..count {
        writeln!(fields, "    f{i}: Bytes | (Int, Int),").unwrap();
    }

    format!(
        "{source}
struct Fields {{
{fields}}}

fn main(x: Fields) -> Int {{
    if x is G{count} {{
        {body}
    }}
    0
}}
"
    )
}

#[test]
fn fields_after_nested_unions_are_read_and_narrowed_in_few_steps() {
    let steps = |count: usize| {
        let last = count - 1;
        let source = narrowed_by_nested_unions(
            count,
            &format!("if x.f{last} is Bytes32 {{ return x.f{last}.length; }}"),
        );
        let (compiled, steps) = count_steps(|| compile(&source));
        compiled.assert_no_errors();
        steps
    };

    // Doubling the number of unions on the way to the field would square the steps if they were
    // exponential, rather than multiplying them by a few
    let (few, many) = (steps(7), steps(14));
    assert!(many < few * 6, "took {few} steps, then {many}");
}

/// Each step of the path to a field used to substitute the rest of the struct again, which was
/// quadratic in the number of fields.
#[test]
fn reading_a_field_substitutes_its_struct_once() {
    let steps = |count: usize| {
        let mut fields = String::new();

        for i in 0..count {
            writeln!(fields, "    f{i}: Int,").unwrap();
        }

        let last = count - 1;
        let source =
            format!("struct Fields {{\n{fields}}}\n\nfn main(x: Fields) -> Int {{ x.f{last} }}\n");
        let (compiled, steps) = count_steps(|| compile(&source));
        compiled.assert_no_errors();
        steps
    };

    let (few, many) = (steps(100), steps(200));
    assert!(many < few * 3, "took {few} steps, then {many}");
}

#[test]
fn guards_between_types_that_do_not_overlap_are_errors() {
    let compiled = compile(
        "
        fn main(x: Int) -> Bool {
            x is (Int, Int)
        }
        ",
    );

    assert_eq!(
        compiled.errors(),
        ["3:13 IncompatibleGuard(\"Int\", \"(Int, Int)\")"]
    );
}

#[test]
fn guards_cannot_check_function_or_generic_types() {
    let compiled = compile(
        "
        fn main<T>(x: Int | fn() -> Int, y: T | Int) -> Bool {
            x is fn() -> Int && y is T
        }
        ",
    );

    assert_eq!(
        compiled.errors(),
        ["3:13 FunctionTypeCheck", "3:33 GenericTypeCheck"]
    );
}

#[test]
fn guards_on_one_part_narrow_the_others() {
    let x = "x: (0, Int) | (1, Bytes32) | (2, nil)";

    assert_eq!(
        x_types(x, "Any", "if x.first is 0 { x } else { x }"),
        [
            "`x`: (0, Int) | (1, Bytes32) | (2, nil)",
            "`x`: (0, Int)",
            "`x`: (1, Bytes32) | (2, nil)"
        ]
    );

    // A failed `&&` could be because of either operand, so nothing is ruled out
    assert_eq!(
        x_types(
            x,
            "Any",
            "if x.first is 1 && x.rest is Bytes32 { nil } else { x }"
        )
        .last()
        .unwrap(),
        "`x`: (0, Int) | (1, Bytes32) | (2, nil)"
    );
}

/// The guards contradict each other, so what's left depends on which one is applied first. That
/// has to be the same each time, or the program would only compile some of the time.
#[test]
fn guards_on_several_parts_are_applied_in_order() {
    for _ in 0..20 {
        assert_eq!(
            x_types(
                "x: ((0, 1), (6, Int)) | ((1, 1), (5, Bytes32))",
                "Any",
                "if (x.first.first is 0) & (x.rest.first is 5) { x } else { nil }",
            )
            .last()
            .unwrap(),
            "`x`: ((0, 1), (Never, Int))"
        );
    }
}
