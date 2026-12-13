use tower_lsp_server::ls_types::{CompletionItem, CompletionItemKind, CompletionResponse};

use super::{TestProject, apply_edits};

fn imports(project: &TestProject) -> Vec<CompletionItem> {
    project
        .completion_items()
        .unwrap_or_default()
        .into_iter()
        .filter(|item| item.additional_text_edits.is_some())
        .collect()
}

fn paths(project: &TestProject) -> Vec<String> {
    let mut paths = imports(project)
        .into_iter()
        .map(|item| item.label_details.unwrap().description.unwrap())
        .collect::<Vec<_>>();
    paths.sort();
    paths
}

fn accept(project: &TestProject, source: &str, prefix: &str) -> String {
    let mut items = imports(project);
    assert_eq!(items.len(), 1, "{items:#?}");
    let item = items.pop().unwrap();
    let text = source.replace(&format!("{prefix}$0"), &item.label);
    let fixed = apply_edits(&text, item.additional_text_edits.unwrap());
    let diagnostics = project.change("main.rue", Some(&fixed));
    assert!(!diagnostics.contains("Error:"), "{fixed}\n{diagnostics}");
    fixed
}

const MATH: &str = "/// Double a number.\nexport fn twice(n: Int) -> Int { n + n }\n";

#[test]
fn function() {
    let source = "/// Entry.\r\nfn main() -> Int { twi$0(5) }\r\n";
    let project = TestProject::new(&[("main.rue", source), ("math.rue", MATH)]);
    let items = imports(&project);
    assert_eq!(items.len(), 1);
    assert_eq!(items[0].kind, Some(CompletionItemKind::FUNCTION));
    assert!(items[0].documentation.is_some());
    assert_eq!(
        items[0].label_details.as_ref().unwrap().detail.as_deref(),
        Some(" fn(n: Int) -> Int")
    );
    assert_eq!(
        accept(&project, source, "twi"),
        "import math::twice;\r\n\r\n/// Entry.\r\nfn main() -> Int { twice(5) }\r\n"
    );
}

#[test]
fn group_single_import() {
    let source = "import math::ONE;\n\nfn main() -> Int { twi$0(ONE) }";
    let math = format!("{MATH}export const ONE: Int = 1;");
    let project = TestProject::new(&[("main.rue", source), ("math.rue", &math)]);
    assert_eq!(
        accept(&project, source, "twi"),
        "import math::{ONE, twice};\n\nfn main() -> Int { twice(ONE) }"
    );
}

#[test]
fn compact_inline_module() {
    let source = "const NUMBER: Int = 1;\nmod inner { fn f() -> Int { NUMB$0 } }";
    let project = TestProject::new(&[("main.rue", source)]);
    assert_eq!(
        accept(&project, source, "NUMB"),
        "const NUMBER: Int = 1;\nmod inner { import super::NUMBER;\n\n    fn f() -> Int { NUMBER } }"
    );
}

#[test]
fn nested_inline_module() {
    let source = "const NUMBER: Int = 1;\nmod outer {\n    mod inner {\n        #![allow(unused_function)]\n        fn f() -> Int { NUMB$0 }\n    }\n}";
    let project = TestProject::new(&[("main.rue", source)]);
    assert_eq!(
        accept(&project, source, "NUMB"),
        source
            .replace("NUMB$0", "NUMBER")
            .replace("fn f", "import super::super::NUMBER;\n\n        fn f")
    );
}

#[test]
fn project_type() {
    let source = "fn main(x: Amou$0) -> Int { x }";
    let project = TestProject::new(&[
        ("main.rue", source),
        (
            "lib/types.rue",
            "export type Amount = Int;\nexport const AmountValue: Int = 1;",
        ),
    ]);
    assert!(
        matches!(project.completion_response(), Some(CompletionResponse::List(list)) if !list.is_incomplete)
    );
    assert_eq!(
        accept(&project, source, "Amou"),
        "import lib::types::Amount;\n\nfn main(x: Amount) -> Int { x }"
    );
}

#[test]
fn std_type() {
    let project = TestProject::with_manifest(
        Some("[compiler]\nentrypoint = \".\"\n"),
        &[("main.rue", "fn main(x: NotarizedP$0) -> Int { 0 }")],
    );
    assert_eq!(paths(&project), ["std::offer::NotarizedPayment"]);
}

#[test]
fn visibility_and_reexports() {
    let project = TestProject::new(&[
        ("main.rue", "fn main() -> Int { twi$0(1) }"),
        ("a.rue", MATH),
        ("b.rue", MATH),
        (
            "c.rue",
            "export mod inner { export fn twice() -> Int { 1 } }\nexport inner::twice;",
        ),
        ("d.rue", "fn twice() -> Int { 2 }"),
        ("e.rue", "export missing::twice;"),
    ]);
    assert_eq!(paths(&project), ["a::twice", "b::twice", "c::twice"]);
}

#[test]
fn skip_in_scope_and_non_path_contexts() {
    for source in [
        "import math::twice; fn main() -> Int { twi$0(1) }",
        "fn main(twice: Int) -> Int { twi$0 }",
        "fn main() -> Int { math::twi$0 }",
        "fn main() -> Int { missing::twi$0 }",
        "fn main() -> Int { x.twi$0 }",
        "fn main() -> Int { $0 }",
        "fn main() -> Int { \"twi$0\" }",
        "fn main() -> Int { 1 } // twi$0",
        "import math::twi$0;",
        "fn main(x: twi$0) -> Int { 1 }",
    ] {
        let project = TestProject::new(&[("main.rue", source), ("math.rue", MATH)]);
        assert!(paths(&project).is_empty(), "{source}");
    }
}

#[test]
fn variant_and_struct() {
    let source = "enum Shape { Empty, Circle { radius: Int } }\nfn main() -> Shape { Emp$0 }";
    let project = TestProject::new(&[("main.rue", source)]);
    assert_eq!(
        accept(&project, source, "Emp"),
        format!(
            "import Shape::Empty;\n\n{}",
            source.replace("Emp$0", "Empty")
        )
    );

    let source =
        "import shapes::SIZE; // Keep this\nfn main() -> shapes::Point { Poi$0 { x: SIZE } }";
    let project = TestProject::new(&[
        ("main.rue", source),
        (
            "shapes.rue",
            "export const SIZE: Int = 3; export struct Point { x: Int }",
        ),
    ]);
    assert_eq!(
        accept(&project, source, "Poi"),
        format!(
            "import shapes::Point;\n{}",
            source.replace("Poi$0", "Point")
        )
    );
}

#[test]
fn same_spelling_in_multiple_namespaces() {
    let project = TestProject::new(&[
        ("main.rue", "type Number = Int; fn main() -> Int { Numb$0 }"),
        (
            "other.rue",
            "export type Number = Int; export const Number: Int = 42;",
        ),
    ]);
    assert!(paths(&project).is_empty());
}

#[test]
fn local_before_fuzzy_import() {
    let project = TestProject::new(&[
        ("main.rue", "fn main(my_twice: Int) -> Int { twi$0 }"),
        ("math.rue", MATH),
    ]);
    let items = project.completion_items().unwrap();
    assert_eq!(items.first().unwrap().label, "my_twice");
    let local = items.first().unwrap().sort_text.as_ref().unwrap();
    let import = items.iter().find(|item| item.label == "twice").unwrap();
    assert!(local < import.sort_text.as_ref().unwrap());
    assert_eq!(paths(&project), ["math::twice"]);
}

#[test]
fn refresh_after_empty_prefix() {
    for source in ["fn main() -> Int { $0 }", "fn main(x: $0) -> Int { 0 }"] {
        let project = TestProject::new(&[("main.rue", source), ("math.rue", MATH)]);
        assert!(
            matches!(project.completion_response(), Some(CompletionResponse::List(list)) if list.is_incomplete),
            "{source}"
        );
    }
}

#[test]
fn ambiguous_glob_reexports() {
    let project = TestProject::new(&[(
        "main.rue",
        r"
mod both {
    mod a { export const VALUE: Int = 1; export mod nested { export const VALUE_A: Int = 1; } }
    mod b { export const VALUE: Int = 2; export mod nested { export const VALUE_B: Int = 2; } }
    export a::*;
    export b::*;
}
fn main() -> Int { VAL$0 }
",
    )]);
    assert!(paths(&project).is_empty());
}

#[test]
fn module_import() {
    let source = "fn main(x: typ$0::Amount) -> Int { x }";
    let project = TestProject::new(&[
        ("main.rue", source),
        ("lib/types.rue", "export type Amount = Int;"),
    ]);
    assert_eq!(
        accept(&project, source, "typ"),
        "import lib::types;\n\nfn main(x: types::Amount) -> Int { x }"
    );
}

#[test]
fn module_in_initializer() {
    let source = "fn main() -> lib::types::Point { typ$0::Point { x: 1 } }";
    let project = TestProject::new(&[
        ("main.rue", source),
        ("lib/types.rue", "export struct Point { x: Int }"),
    ]);
    assert_eq!(
        accept(&project, source, "typ"),
        format!("import lib::types;\n\n{}", source.replace("typ$0", "types"))
    );
}

#[test]
fn extend_import_group() {
    let math = format!("{MATH}export const first: Int = 1; export const zero: Int = 0;");
    for (before, after) in [
        ("{zero, first}", "{first, twice, zero}"),
        ("{first, zero,}", "{first, twice, zero,}"),
        (
            "{\r\n\tzero,\r\n\tfirst,\r\n}",
            "{\r\n\tfirst,\r\n\ttwice,\r\n\tzero,\r\n}",
        ),
        ("{\n    first\n}", "{\n    first,\n    twice\n}"),
    ] {
        let source = format!("import math::{before};\n\nfn main() -> Int {{ twi$0(first) }}");
        let project = TestProject::new(&[("main.rue", &source), ("math.rue", &math)]);
        assert_eq!(
            accept(&project, &source, "twi"),
            source.replace(before, after).replace("twi$0", "twice")
        );
    }
}

#[test]
fn prefer_group_with_same_parent() {
    let source = "import lib::other::one;\nimport lib::math::zero;\nimport lib::math::{three, two};\n\nfn main() -> Int { twi$0(one + zero + two + three) }";
    let math = format!(
        "{MATH}export const zero: Int = 0; export const two: Int = 2; export const three: Int = 3;"
    );
    let project = TestProject::new(&[
        ("main.rue", source),
        ("lib/math.rue", &math),
        ("lib/other.rue", "export const one: Int = 1;"),
    ]);
    assert_eq!(
        accept(&project, source, "twi"),
        source
            .replace("three, two", "three, twice, two")
            .replace("twi$0", "twice")
    );
}

#[test]
fn group_in_enclosing_module_only() {
    let source = "import math::ONE;\nmod nested {\n    import super::math::ONE;\n\n    fn f() -> Int { twi$0(ONE) }\n}";
    let math = format!("{MATH}export const ONE: Int = 1;");
    let project = TestProject::new(&[("main.rue", source), ("math.rue", &math)]);
    assert_eq!(
        accept(&project, source, "twi"),
        source
            .replace("super::math::ONE", "super::math::{ONE, twice}")
            .replace("twi$0", "twice")
    );
}

#[test]
fn preserve_sensitive_imports() {
    let math = format!(
        "{MATH}export const ONE: Int = 1; export const TWO: Int = 2; export mod nested {{ export const TWO: Int = 2; }}"
    );
    for existing in [
        "export math::ONE;",
        "import /* ONE only */ math::ONE;",
        "import math::{ONE,\n    TWO};",
        "import math::{ONE, nested::TWO};",
        "import math::{ONE, // keep\n};",
        "#[allow(unused_import)]\nimport math::ONE;",
        "import math::nested::TWO;",
    ] {
        let source = format!("{existing}\n\nfn main() -> Int {{ twi$0(1) }}");
        let project = TestProject::new(&[("main.rue", &source), ("math.rue", &math)]);
        assert_eq!(
            accept(&project, &source, "twi"),
            format!("import math::twice;\n{}", source.replace("twi$0", "twice"))
        );
    }
}

#[test]
fn preserve_project_spelling() {
    let source = "import project::math::zero;\n\nfn main() -> Int { twi$0(zero) }";
    let math = format!("{MATH}export const zero: Int = 0;");
    let project = TestProject::new(&[("main.rue", source), ("math.rue", &math)]);
    assert_eq!(
        accept(&project, source, "twi"),
        source
            .replace("math::zero", "math::{twice, zero}")
            .replace("twi$0", "twice")
    );
}

#[test]
fn skip_private_parent() {
    let source = "import lib::hidden::ONE;\nfn main() -> Int { twi$0(1) }";
    let project = TestProject::new(&[
        ("main.rue", source),
        (
            "lib.rue",
            "mod hidden { export const ONE: Int = 1; export fn twice(x: Int) -> Int { x + x } }",
        ),
    ]);
    assert!(paths(&project).is_empty());
}

#[test]
fn prefer_group_across_equivalent_paths() {
    let source = "import math::one;\nimport project::math::{three, two};\n\nfn main() -> Int { twi$0(one + two + three) }";
    let math = format!(
        "{MATH}export const one: Int = 1; export const two: Int = 2; export const three: Int = 3;"
    );
    let project = TestProject::new(&[("main.rue", source), ("math.rue", &math)]);
    assert_eq!(
        accept(&project, source, "twi"),
        source
            .replace("three, two", "three, twice, two")
            .replace("twi$0", "twice")
    );
}
