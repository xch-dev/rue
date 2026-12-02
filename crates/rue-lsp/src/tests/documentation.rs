//! Documentation comments: the `///` comments directly before a declaration, which hover,
//! completion and signature help show with it.

use expect_test::{Expect, expect};

use super::TestProject;

#[allow(clippy::needless_pass_by_value)]
fn check_hover(source: &str, expect: Expect) {
    let project = TestProject::new(&[("main.rue", source)]);
    expect.assert_eq(&project.hover());
}

#[test]
fn test_function() {
    check_hover(
        r#"
/// Adds one to the value.
fn incr$0ement(value: Int) -> Int {
    value + 1
}

fn main() -> Int {
    increment(1)
}
"#,
        expect![[r#"
            fn increment(value: Int) -> Int
            /// Adds one to the value.
        "#]],
    );
}

#[test]
fn test_reference() {
    check_hover(
        r#"
/// Adds one to the value.
fn increment(value: Int) -> Int {
    value + 1
}

fn main() -> Int {
    incr$0ement(1)
}
"#,
        expect![[r#"
            fn increment(value: Int) -> Int
            /// Adds one to the value.
        "#]],
    );
}

#[test]
fn test_lines_and_paragraphs() {
    // The space after each `///` is removed, and a line with nothing after its `///` is a blank
    // line in the documentation, which separates paragraphs in Markdown
    check_hover(
        r#"
/// The first line,
///   indented.
///
/// A second paragraph.
const VAL$0UE: Int = 1;

fn main() -> Int {
    VALUE
}
"#,
        expect![[r#"
            const VALUE: Int
            /// The first line,
            ///   indented.
            ///
            /// A second paragraph.
        "#]],
    );
}

#[test]
fn test_attributes() {
    // The comments can be above the attributes, between them, or after them
    check_hover(
        r#"
/// Above.
#[allow(unused_function)]
/// Between.
#[allow(unused_function)]
/// After.
fn unus$0ed() {}

fn main() {}
"#,
        expect![[r#"
            fn unused() -> nil
            /// Above.
            /// Between.
            /// After.
        "#]],
    );
}

#[test]
fn test_modifiers() {
    check_hover(
        r#"
/// Exported.
export inline fn val$0ue() -> Int {
    1
}

fn main() -> Int {
    value()
}
"#,
        expect![[r#"
            inline fn value() -> Int
            /// Exported.
        "#]],
    );
}

#[test]
fn test_not_documentation() {
    // A blank line or another comment between them ends the documentation, and a comment that
    // starts with four slashes, or two, isn't documentation
    check_hover(
        r#"
/// Too far away.

/// Kept.
// A plain comment.
//// Four slashes.
/** A block comment. */
fn val$0ue() -> Int {
    1
}

fn main() -> Int {
    value()
}
"#,
        expect![[r#"
            fn value() -> Int
        "#]],
    );
}

#[test]
fn test_after_code() {
    // A comment at the end of a line of code isn't documentation for what's on the next line
    check_hover(
        r#"
fn main() -> Int {
    value()
}

const ONE: Int = 1; /// Not this.
fn val$0ue() -> Int {
    ONE
}
"#,
        expect![[r#"
            fn value() -> Int
        "#]],
    );
}

#[test]
fn test_struct_and_fields() {
    check_hover(
        r#"
/// A point.
struct Po$0int {
    /// Across.
    x: Int,
    y: Int,
}

fn main(point: Point) -> Int {
    point.x + point.y
}
"#,
        expect![[r#"
            struct Point {
                x: Int,
                y: Int,
            }
            /// A point.
        "#]],
    );
}

#[test]
fn test_field_reference() {
    check_hover(
        r#"
struct Point {
    /// Across.
    x: Int,
    /// Up.
    y: Int,
}

fn main(point: Point) -> Int {
    point.$0x + point.y
}
"#,
        expect![[r#"
            x: Int
            /// Across.
        "#]],
    );
}

#[test]
fn test_field_after_trailing_comment() {
    // The comment after a field on the same line documents the field on the next line, as in Rust
    check_hover(
        r#"
struct Point {
    x: Int, // Not documentation.
    $0y: Int,
}

fn main(point: Point) -> Int {
    point.x + point.y
}
"#,
        expect![[r#"
            y: Int
        "#]],
    );
}

#[test]
fn test_generic_struct_field() {
    // The field is reached through the struct with its generic filled in
    check_hover(
        r#"
struct Wrapper<T> {
    /// The wrapped value.
    value: T,
}

fn main(wrapper: Wrapper<Int>) -> Int {
    wrapper.$0value
}
"#,
        expect![[r#"
            value: Int
            /// The wrapped value.
        "#]],
    );
}

#[test]
fn test_enum_and_variants() {
    check_hover(
        r#"
/// A direction.
enum Direction {
    /// Toward the top.
    Up,
    Down,
}

fn main() -> Direction {
    Direction::U$0p
}
"#,
        expect![[r#"
            Direction::Up = 0
            /// Toward the top.
        "#]],
    );

    check_hover(
        r#"
/// A direction.
enum Direction {
    Up,
    Down,
}

fn main() -> Dire$0ction {
    Direction::Up
}
"#,
        expect![[r#"
            enum Direction {
                Up = 0,
                Down = 1,
            }
            /// A direction.
        "#]],
    );
}

#[test]
fn test_variant_fields() {
    check_hover(
        r#"
enum Shape {
    Circle {
        /// From the center to the edge.
        radius: Int,
    },
}

fn main(shape: Shape) -> Int {
    shape.$0radius
}
"#,
        expect![[r#"
            radius: Int
            /// From the center to the edge.
        "#]],
    );
}

#[test]
fn test_type_alias_and_module() {
    check_hover(
        r#"
/// An amount of mojos.
type Amo$0unt = Int;

fn main(amount: Amount) -> Amount {
    amount
}
"#,
        expect![[r#"
            type Amount = Int
            /// An amount of mojos.
        "#]],
    );

    check_hover(
        r#"
/// Helpers.
mod helpers {
    export fn one() -> Int {
        1
    }
}

fn main() -> Int {
    help$0ers::one()
}
"#,
        expect![[r#"
            mod helpers
            /// Helpers.
        "#]],
    );
}

#[test]
fn test_completion() {
    let project = TestProject::new(&[(
        "main.rue",
        r#"
/// Adds one to the value.
fn increment(value: Int) -> Int {
    value + 1
}

/// A point.
struct Point {
    /// Across.
    x: Int,
}

fn main(point: Point) -> Int {
    incre$0
}
"#,
    )]);

    expect![[r#"
        increment [Function] fn(value: Int) -> Int
            /// Adds one to the value.
    "#]]
    .assert_eq(&project.documented_completions());

    let project = TestProject::new(&[(
        "main.rue",
        r#"
/// A point.
struct Point {
    /// Across.
    x: Int,
}

fn main(point: Point) -> Int {
    point.$0
}
"#,
    )]);

    expect![[r#"
        x [Field] Int
            /// Across.
    "#]]
    .assert_eq(&project.documented_completions());

    let project = TestProject::new(&[(
        "main.rue",
        r#"
/// A point.
struct Point {
    x: Int,
}

fn main(point: Poi$0) -> Int {
    0
}
"#,
    )]);

    expect![[r#"
        Point [Struct]
            /// A point.
    "#]]
    .assert_eq(&project.documented_completions());
}

#[test]
fn test_signature_help() {
    let project = TestProject::new(&[(
        "main.rue",
        r#"
/// Adds one to the value.
fn increment(value: Int) -> Int {
    value + 1
}

fn main() -> Int {
    increment($0)
}
"#,
    )]);

    expect![[r#"
        > fn increment([value: Int]) -> Int
          /// Adds one to the value.
    "#]]
    .assert_eq(&project.documented_signature_help());

    let project = TestProject::new(&[(
        "main.rue",
        r#"
/// A point.
struct Point {
    /// Across.
    x: Int,
    y: Int,
}

fn main() -> Point {
    Point { $0 }
}
"#,
    )]);

    expect![[r#"
        > Point { [x: Int], y: Int }
          /// A point.
          x: Int:
            /// Across.
    "#]]
    .assert_eq(&project.documented_signature_help());
}

#[test]
fn test_builtin_signature_help() {
    let project = TestProject::new(&[(
        "main.rue",
        r#"
fn main() -> (Int, Int) {
    divmod($0)
}
"#,
    )]);

    expect![[r#"
        > fn divmod([numerator: Int], denominator: Int) -> (Int, Int)
          /// The quotient and remainder of dividing the numerator by the denominator, rounding the quotient down (toward negative infinity), as a pair. It raises an error if the denominator is `0`.
    "#]]
    .assert_eq(&project.documented_signature_help());
}
