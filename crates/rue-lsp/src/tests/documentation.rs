//! Documentation comments: the `///` comments directly before a declaration, which hover,
//! completion and signature help show with it. Which comments are documentation is tested in the
//! compiler (`documentation_tests.rs`).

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
fn test_generic_struct_field() {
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

#[test]
fn test_enum_completion() {
    // A unit variant is completed as the constant for it, and the enum through the namespace of its
    // variants, which are both shown with the documentation of what they refer to
    let source = |cursor: &str| {
        format!(
            "/// A direction.\nenum Direction {{\n    /// Toward the top.\n    Up,\n    Down,\n}}\n\nfn main() -> Direction {{\n    {cursor}\n}}\n"
        )
    };

    let project = TestProject::new(&[("main.rue", &source("Direction::U$0"))]);
    expect![[r#"
        Up [EnumMember] Direction::Up
            /// Toward the top.
    "#]]
    .assert_eq(&project.documented_completions());

    let project = TestProject::new(&[("main.rue", &source("Directio$0"))]);
    expect![[r#"
        Direction [Enum]
            /// A direction.
    "#]]
    .assert_eq(&project.documented_completions());
}

#[test]
fn test_generic_struct_completion_and_signature_help() {
    // The fields and the struct are reached through the struct with its generic filled in, which
    // isn't the type they're declared in
    let source = |body: &str| {
        format!(
            "/// A wrapped value.\nstruct Wrapper<T> {{\n    /// The value.\n    value: T,\n}}\n\nfn main(wrapper: Wrapper<Int>) -> Wrapper<Int> {{\n    {body}\n}}\n"
        )
    };

    let project = TestProject::new(&[("main.rue", &source("wrapper.$0\n    wrapper"))]);
    expect![[r#"
        value [Field] Int
            /// The value.
    "#]]
    .assert_eq(&project.documented_completions());

    let project = TestProject::new(&[("main.rue", &source("Wrapper { $0 }"))]);
    expect![[r#"
        > Wrapper { [value: T] }
          /// A wrapped value.
          value: T:
            /// The value.
    "#]]
    .assert_eq(&project.documented_signature_help());
}

#[test]
fn test_path_type_completion() {
    // A type reached through a path, such as a variant with fields
    let project = TestProject::new(&[(
        "main.rue",
        "enum Shape {\n    /// A round shape.\n    Circle {\n        radius: Int,\n    },\n}\n\nfn main() -> Shape {\n    Shape::Cir$0\n}\n",
    )]);

    expect![[r#"
        Circle [EnumMember]
            /// A round shape.
    "#]]
    .assert_eq(&project.documented_completions());
}

#[test]
fn test_alias_signature_help() {
    // An initializer through an alias shows the alias's documentation, like hover does on its name
    let project = TestProject::new(&[(
        "main.rue",
        "/// A point.\nstruct Point {\n    /// Across.\n    x: Int,\n}\n\n/// A location.\ntype Location = Point;\n\nfn main() -> Location {\n    Location { $0 }\n}\n",
    )]);

    expect![[r#"
        > Location { [x: Int] }
          /// A location.
          x: Int:
            /// Across.
    "#]]
    .assert_eq(&project.documented_signature_help());
}
