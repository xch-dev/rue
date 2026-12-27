use expect_test::{Expect, expect};

use crate::{FormatError, FormatOptions, format_source};

mod attributes;
mod comments;
mod imports;
mod regressions;

#[allow(clippy::needless_pass_by_value)]
fn check(input: &str, expected: Expect) {
    let output = format_source(input, &FormatOptions::default()).expect("source should format");
    expected.assert_eq(&output);
    assert_eq!(
        format_source(&output, &FormatOptions::default()).unwrap(),
        output
    );
}

#[test]
fn items_blocks_and_expressions() {
    check(
        "inline   const VALUE:Int=1+2*3;\nfn main( x:Int)->Int{let y=x+VALUE;y}",
        expect![[r#"
            inline const VALUE: Int = 1 + 2 * 3;

            fn main(x: Int) -> Int {
                let y = x + VALUE;
                y
            }
        "#]],
    );
}

#[test]
fn types_bindings_generics_and_imports() {
    check(
        "import foo::*; import foo::{bar,baz,}; type Pair<T>=(T,T,); fn take<T>(...[a,{x:y}]:[T,...T])->fn(a:T)->T{}",
        expect![[r#"
            import foo::*;
            import foo::{bar, baz};

            type Pair<T> = (T, T);

            fn take<T>(...[a, { x: y }]: [T, ...T]) -> fn(a: T) -> T {}
        "#]],
    );
}

#[test]
fn preserves_one_intentional_blank_line() {
    check(
        "fn main(){\n\nlet a=1;\n\n\nlet b=2;\na+b\n\n}",
        expect![[r#"
            fn main() {
                let a = 1;

                let b = 2;
                a + b
            }
        "#]],
    );
}

#[test]
fn removes_blank_lines_adjacent_to_braced_delimiters() {
    check(
        "fn main()->List<Condition>{[CreateCoinAnnouncement{\n\nmessage:nil,\n\n},]}",
        expect![[r#"
            fn main() -> List<Condition> {
                [CreateCoinAnnouncement { message: nil }]
            }
        "#]],
    );
}

#[test]
fn width_breaks_delimited_groups() {
    let options = FormatOptions {
        max_width: 30,
        ..FormatOptions::default()
    };
    let output = format_source(
        "fn main(first:VeryLongType,second:VeryLongType)->VeryLongType{first(second,second)}",
        &options,
    )
    .unwrap();
    expect![[r#"
        fn main(
            first: VeryLongType,
            second: VeryLongType,
        ) -> VeryLongType {
            first(second, second)
        }
    "#]]
    .assert_eq(&output);
    assert_eq!(format_source(&output, &options).unwrap(), output);
}

#[test]
fn spaces_at_the_end_of_a_line_do_not_count_toward_the_width() {
    // Found by the property tests: the space after `/* block */`, which is removed since `)` goes
    // on the next line, made the call too wide to fit on the first format but not on the second
    let options = FormatOptions {
        max_width: 30,
        indent_width: 3,
        ..FormatOptions::default()
    };
    let output =
        format_source("fn f() {\n    a & (b == c(d) /* block */ );\n}\n", &options).unwrap();
    expect![[r#"
        fn f() {
           a
              & (
                 b == c(d) /* block */
              );
        }
    "#]]
    .assert_eq(&output);
}

#[test]
fn strings_use_double_quotes_by_default() {
    check(
        r#"fn main() { ['plain', 'it\'s', 'say "hi"', 'a"b\'c', "\'", '\n\\', 'line \
    continued'] }"#,
        expect![[r#"
            fn main() {
                ["plain", "it's", 'say "hi"', "a\"b'c", "'", "\n\\", "line \
                continued"]
            }
        "#]],
    );
}

#[test]
fn strings_use_single_quotes_when_configured() {
    let options = FormatOptions {
        single_quote: true,
        ..FormatOptions::default()
    };
    let output = format_source(
        r#"fn main() { ["plain", "it's", 'say "hi"', "a\"b'c", "\"", "\x41"] }"#,
        &options,
    )
    .unwrap();
    expect![[r#"
        fn main() {
            ['plain', "it's", 'say "hi"', 'a"b\'c', '"', '\x41']
        }
    "#]]
    .assert_eq(&output);
    assert_eq!(format_source(&output, &options).unwrap(), output);
}

#[test]
fn malformed_input_is_rejected() {
    let error = format_source("fn main( {", &FormatOptions::default()).unwrap_err();
    assert!(matches!(error, FormatError::Parse { .. }));
}

#[test]
fn all_expression_families() {
    check(
        "fn f(x:Int)->Int{debug fn<T>(a:T):T=>a;assert x is Int;return if x>0{{x}.field as Int}else{const{x}};}",
        expect![[r#"
            fn f(x: Int) -> Int {
                debug fn<T>(a: T): T => a;
                assert x is Int;
                return if x > 0 {
                    { x }.field as Int
                } else {
                    const { x }
                };
            }
        "#]],
    );
}

#[test]
fn indexes_and_slices() {
    check(
        "fn f(a:Bytes,i:Int)->Bytes{a [ 0 ]+a[ i .. ]+a[ .. i ]+a[i+1 .. i*2]+a . length[0]+f(a,i) [1..] [ ..2 ]+(a+a) [i]+-a[0]+a[ /* c */ 1 ..2]}",
        expect![[r#"
            fn f(a: Bytes, i: Int) -> Bytes {
                a[0]
                    + a[i..]
                    + a[..i]
                    + a[i + 1..i * 2]
                    + a.length[0]
                    + f(a, i)[1..][..2]
                    + (a + a)[i]
                    + -a[0]
                    + a[/* c */ 1..2]
            }
        "#]],
    );
}

#[test]
fn brackets_attach_to_the_value_before_them() {
    check(
        "fn f(a:Bytes,i:Int)->Bytes{let v=a\n    [i]\n    [..2];v+a // one\n[0]+a /* two */ [1..]}",
        expect![[r#"
            fn f(a: Bytes, i: Int) -> Bytes {
                let v = a[i][..2];
                v
                    + a // one
                    [0]
                    + a /* two */ [1..]
            }
        "#]],
    );
}

#[test]
fn long_index_breaks_inside_brackets() {
    check(
        "fn f(a:Bytes,i:Int)->Bytes{let x=some_function_with_a_long_name(a,i)[another_function_with_a_long_name(i,i,i,i)+100000000000000..another_function_with_a_long_name(i,i,i,i)+200000000000000];a[\n// comment\n0]+a[if i>1{2}else{3}]}",
        expect![[r#"
            fn f(a: Bytes, i: Int) -> Bytes {
                let x = some_function_with_a_long_name(a, i)[
                    another_function_with_a_long_name(i, i, i, i)
                        + 100000000000000..another_function_with_a_long_name(i, i, i, i) + 200000000000000
                ];
                a[
                    // comment
                    0
                ]
                    + a[
                        if i > 1 {
                            2
                        } else {
                            3
                        }
                    ]
            }
        "#]],
    );
}

#[test]
fn standalone_comment_inside_broken_group() {
    check(
        "fn main(){[// explain\n1]}",
        expect![[r#"
            fn main() {
                [
                    // explain
                    1,
                ]
            }
        "#]],
    );
}

#[test]
fn short_binary_expressions_stay_flat() {
    check(
        "fn main(){let num=42;fn()=>num+num}",
        expect![[r#"
            fn main() {
                let num = 42;
                fn() => num + num
            }
        "#]],
    );
}

#[test]
fn nested_delimiters_use_single_indent() {
    let options = FormatOptions {
        max_width: 40,
        ..FormatOptions::default()
    };
    let output = format_source(
        "fn main(){assert tree_hash(fizz_buzz(1,15))==tree_hash([1,2,3,4,5,6]);}",
        &options,
    )
    .unwrap();
    expect![[r#"
        fn main() {
            assert tree_hash(fizz_buzz(
                1,
                15,
            )) == tree_hash([1, 2, 3, 4, 5, 6]);
        }
    "#]]
    .assert_eq(&output);
    assert_eq!(format_source(&output, &options).unwrap(), output);
}

#[test]
fn binary_chain_uses_one_continuation_indent() {
    let options = FormatOptions {
        max_width: 24,
        ..FormatOptions::default()
    };
    let output =
        format_source("fn main(){first_value+second_value+third_value}", &options).unwrap();
    expect![[r#"
        fn main() {
            first_value
                + second_value
                + third_value
        }
    "#]]
    .assert_eq(&output);
    assert_eq!(format_source(&output, &options).unwrap(), output);
}

#[test]
fn binary_precedence_adds_nested_continuation_indent() {
    let options = FormatOptions {
        max_width: 30,
        ..FormatOptions::default()
    };
    let output = format_source("fn main(){first+another*third/fourth-first}", &options).unwrap();
    expect![[r#"
        fn main() {
            first
                + another
                    * third
                    / fourth
                - first
        }
    "#]]
    .assert_eq(&output);
    assert_eq!(format_source(&output, &options).unwrap(), output);
}

#[test]
fn higher_precedence_operands_indent_on_both_sides() {
    let options = FormatOptions {
        max_width: 18,
        ..FormatOptions::default()
    };
    let output =
        format_source("fn main(){first*second/third+fourth-fifth*sixth}", &options).unwrap();
    expect![[r#"
        fn main() {
            first
                    * second
                    / third
                + fourth
                - fifth
                    * sixth
        }
    "#]]
    .assert_eq(&output);
    assert_eq!(format_source(&output, &options).unwrap(), output);
}

#[test]
fn flat_comparison_does_not_indent_its_operand() {
    let options = FormatOptions {
        max_width: 40,
        ..FormatOptions::default()
    };
    let output = format_source(
        "fn main(){assert value==first_value+second_value+third_value;}",
        &options,
    )
    .unwrap();
    expect![[r#"
        fn main() {
            assert value == first_value
                + second_value
                + third_value;
        }
    "#]]
    .assert_eq(&output);
    assert_eq!(format_source(&output, &options).unwrap(), output);
}

#[test]
fn broken_comparison_indents_its_operand() {
    let options = FormatOptions {
        max_width: 20,
        ..FormatOptions::default()
    };
    let output = format_source(
        "fn main(){assert long_value_name==first_value+second_value+third_value;}",
        &options,
    )
    .unwrap();
    expect![[r#"
        fn main() {
            assert long_value_name
                == first_value
                    + second_value
                    + third_value;
        }
    "#]]
    .assert_eq(&output);
    assert_eq!(format_source(&output, &options).unwrap(), output);
}

#[test]
fn flat_comparison_inside_broken_chain_does_not_indent_its_operand() {
    let options = FormatOptions {
        max_width: 40,
        ..FormatOptions::default()
    };
    let output = format_source(
        "fn main(){assert is_ready&&value==first_value+second_value+third_value;}",
        &options,
    )
    .unwrap();
    expect![[r#"
        fn main() {
            assert is_ready
                && value == first_value
                    + second_value
                    + third_value;
        }
    "#]]
    .assert_eq(&output);
    assert_eq!(format_source(&output, &options).unwrap(), output);
}

#[test]
fn flat_comparison_keeps_nested_operand_tiers() {
    let options = FormatOptions {
        max_width: 40,
        ..FormatOptions::default()
    };
    let output = format_source(
        "fn main(){assert value==first_value+second_value*third_value*fourth_value;}",
        &options,
    )
    .unwrap();
    expect![[r#"
        fn main() {
            assert value == first_value
                + second_value
                    * third_value
                    * fourth_value;
        }
    "#]]
    .assert_eq(&output);
    assert_eq!(format_source(&output, &options).unwrap(), output);
}

#[test]
fn comparison_breaks_with_broken_left_operand() {
    let options = FormatOptions {
        max_width: 60,
        ..FormatOptions::default()
    };
    let output = format_source(
        "fn main(){assert first_value+second_value+third==fourth_value+fifth_value+sixth;}",
        &options,
    )
    .unwrap();
    expect![[r#"
        fn main() {
            assert first_value
                    + second_value
                    + third
                == fourth_value
                    + fifth_value
                    + sixth;
        }
    "#]]
    .assert_eq(&output);
    assert_eq!(format_source(&output, &options).unwrap(), output);
}

#[test]
fn binary_precedence_tiers_stack_continuation_indents() {
    let options = FormatOptions {
        max_width: 24,
        ..FormatOptions::default()
    };
    let output = format_source(
        "fn main(){alpha||bravo&&charlie==delta|echo^foxtrot&golf<<hotel+india*juliet}",
        &options,
    )
    .unwrap();
    expect![[r#"
        fn main() {
            alpha
                || bravo
                    && charlie
                        == delta
                            | echo
                                ^ foxtrot
                                    & golf
                                        << hotel
                                            + india
                                                * juliet
        }
    "#]]
    .assert_eq(&output);
    assert_eq!(format_source(&output, &options).unwrap(), output);
}

#[test]
fn parenthesized_binary_expressions_are_layout_boundaries() {
    let options = FormatOptions {
        max_width: 24,
        ..FormatOptions::default()
    };
    let output = format_source("fn main(){first+(second*third/fourth)-fifth}", &options).unwrap();
    expect![[r#"
        fn main() {
            first
                + (
                    second
                        * third
                        / fourth
                )
                - fifth
        }
    "#]]
    .assert_eq(&output);
    assert_eq!(format_source(&output, &options).unwrap(), output);
}

#[test]
fn binary_precedence_obeys_exact_width_and_custom_indent() {
    let exact = FormatOptions {
        max_width: 24,
        indent_width: 2,
        ..FormatOptions::default()
    };
    let flat = format_source("fn main(){first+second*third}", &exact).unwrap();
    expect![[r#"
        fn main() {
          first + second * third
        }
    "#]]
    .assert_eq(&flat);

    let narrow = FormatOptions {
        max_width: 23,
        indent_width: 2,
        ..FormatOptions::default()
    };
    let wrapped = format_source("fn main(){first+second*third}", &narrow).unwrap();
    expect![[r#"
        fn main() {
          first
            + second
              * third
        }
    "#]]
    .assert_eq(&wrapped);
    assert_eq!(format_source(&wrapped, &narrow).unwrap(), wrapped);
}

#[test]
fn binary_operators_inside_if_are_not_chain_members() {
    check(
        r#"fn main(){1+if char=="["{2}else if char=="]"{3}else{4}}"#,
        expect![[r#"
            fn main() {
                1
                    + if char == "[" {
                        2
                    } else if char == "]" {
                        3
                    } else {
                        4
                    }
            }
        "#]],
    );
}

#[test]
fn wrapped_condition_places_open_brace_on_own_line() {
    let options = FormatOptions {
        max_width: 30,
        ..FormatOptions::default()
    };
    let output = format_source(
        "fn main(){if first_condition&&second_condition{return 1;}0}",
        &options,
    )
    .unwrap();
    expect![[r#"
        fn main() {
            if first_condition
                && second_condition
            {
                return 1;
            }
            0
        }
    "#]]
    .assert_eq(&output);
    assert_eq!(format_source(&output, &options).unwrap(), output);
}

#[test]
fn wrapped_function_headers_place_open_brace_on_own_line() {
    let options = FormatOptions {
        max_width: 34,
        ..FormatOptions::default()
    };
    let output = format_source(
        "fn parameters(first: FirstType, second: SecondType){0}\nfn result()->FirstVariant|SecondVariant|ThirdVariant{0}",
        &options,
    )
    .unwrap();
    expect![[r#"
        fn parameters(
            first: FirstType,
            second: SecondType,
        ) {
            0
        }

        fn result() -> FirstVariant
            | SecondVariant
            | ThirdVariant
        {
            0
        }
    "#]]
    .assert_eq(&output);
    assert_eq!(format_source(&output, &options).unwrap(), output);
}

#[test]
fn comparison_wraps_rhs_inside_logical_chain() {
    let options = FormatOptions {
        max_width: 35,
        ..FormatOptions::default()
    };
    let output = format_source(
        "fn main(){let x=first_condition&&second_value==call(first,second,third);}",
        &options,
    )
    .unwrap();
    expect![[r#"
        fn main() {
            let x = first_condition
                && second_value == call(
                    first,
                    second,
                    third,
                );
        }
    "#]]
    .assert_eq(&output);
    assert_eq!(format_source(&output, &options).unwrap(), output);
}

#[test]
fn generic_trailing_commas_follow_layout() {
    check(
        "fn flat<T,>(){}",
        expect![[r#"
            fn flat<T>() {}
        "#]],
    );

    let options = FormatOptions {
        max_width: 30,
        ..FormatOptions::default()
    };
    let output = format_source(
        "fn example<FirstLongParameter,SecondLongParameter>(){}",
        &options,
    )
    .unwrap();
    expect![[r#"
        fn example<
            FirstLongParameter,
            SecondLongParameter,
        >() {}
    "#]]
    .assert_eq(&output);
    assert_eq!(format_source(&output, &options).unwrap(), output);
}

#[test]
fn union_type_operators_lead_continuation_lines() {
    let options = FormatOptions {
        max_width: 32,
        ..FormatOptions::default()
    };
    let output = format_source(
        "type Condition = FirstVariant | SecondVariant | ThirdVariant;",
        &options,
    )
    .unwrap();
    expect![[r#"
        type Condition = FirstVariant
            | SecondVariant
            | ThirdVariant;
    "#]]
    .assert_eq(&output);
    assert_eq!(format_source(&output, &options).unwrap(), output);
}

#[test]
fn compact_items_are_grouped() {
    check(
        "const FIRST:Int=1;\nconst SECOND:Int=2;\n\nconst THIRD:Int=3;\nconst FOURTH:Int=4;\n\ntype A=Int;\ntype B=Int;\n\nfn main(){}",
        expect![[r#"
            const FIRST: Int = 1;
            const SECOND: Int = 2;

            const THIRD: Int = 3;
            const FOURTH: Int = 4;

            type A = Int;
            type B = Int;

            fn main() {}
        "#]],
    );
}

#[test]
fn block_items_separate_implicit_return_expression() {
    check(
        "fn recurse(items: List<Int>) -> Int { if items is nil { return 0; } recurse(items.rest) }",
        expect![[r#"
            fn recurse(items: List<Int>) -> Int {
                if items is nil {
                    return 0;
                }
                recurse(items.rest)
            }
        "#]],
    );
}

#[test]
fn empty_files_line_endings_and_final_newline() {
    assert_eq!(format_source("", &FormatOptions::default()).unwrap(), "\n");
    assert_eq!(
        format_source(" \t\r\n\r\n", &FormatOptions::default()).unwrap(),
        "\n"
    );
    check(
        "const FIRST:Int=1;\r\nconst SECOND:Int=2;",
        expect![[r#"
            const FIRST: Int = 1;
            const SECOND: Int = 2;
        "#]],
    );
}

#[test]
fn item_modifiers_modules_and_extern_functions() {
    check(
        r#"export mod api{export type Result<T>=T|nil;export struct Wrapper<T>{value:T}export inline const DEFAULT:Int=1;test fn smoke()->Int{DEFAULT}extern fn foreign(value:Int)->Int from "./foreign.hex";}"#,
        expect![[r#"
            export mod api {
                export type Result<T> = T | nil;
                export struct Wrapper<T> {
                    value: T,
                }
                export inline const DEFAULT: Int = 1;
                test fn smoke() -> Int {
                    DEFAULT
                }
                extern fn foreign(value: Int) -> Int from "./foreign.hex";
            }
        "#]],
    );
}

#[test]
fn bodyless_extern_functions_can_form_compact_groups() {
    check(
        "extern fn first()->Int from \"./first.hex\";\nextern fn second()->Int from \"./second.hex\";\n\nextern fn third()->Int from \"./third.hex\";\nextern fn with_body()->Int{1}",
        expect![[r#"
            extern fn first() -> Int from "./first.hex";
            extern fn second() -> Int from "./second.hex";

            extern fn third() -> Int from "./third.hex";

            extern fn with_body() -> Int {
                1
            }
        "#]],
    );
}

#[test]
fn constants_that_wrap_format_idempotently() {
    check(
        "const A: Int = 1;\nconst B: Int = first_long_operand + second_long_operand + third_long_operand + fourth_long_operand + fifth;",
        expect![[r#"
            const A: Int = 1;

            const B: Int = first_long_operand
                + second_long_operand
                + third_long_operand
                + fourth_long_operand
                + fifth;
        "#]],
    );
}

#[test]
fn compact_groups_depend_on_the_formatted_items() {
    // A type alias that wraps is separated from its neighbours, and its attributes don't count
    check(
        "type A = Int;\n#[allow(unused_type_alias)]\ntype B = first_long_type_name | second_long_type_name | third_long_type_name | fourth_type_name | fifth;\ntype C = Int;",
        expect![[r#"
            type A = Int;

            #[allow(unused_type_alias)]
            type B = first_long_type_name
                | second_long_type_name
                | third_long_type_name
                | fourth_type_name
                | fifth;

            type C = Int;
        "#]],
    );
    // A constant that's on several lines in the source but fits on one joins the group
    check(
        "const A: Int = 1;\nconst B: Int =\n    2;\nconst C: Int = 3;",
        expect![[r#"
            const A: Int = 1;
            const B: Int = 2;
            const C: Int = 3;
        "#]],
    );
    // A trailing comment that makes a constant wrap separates it too
    check(
        "const A: Int = 1;\nconst B: Int = first_long_operand + second_long_operand + third_operand; // a much longer trailing comment",
        expect![[r#"
            const A: Int = 1;

            const B: Int = first_long_operand
                + second_long_operand
                + third_operand; // a much longer trailing comment
        "#]],
    );
}

#[test]
fn compact_groups_count_what_comes_before_an_item_on_its_line() {
    // A block comment before a constant counts toward its width, so a constant that only fits on
    // one line without the comment wraps and is separated from its neighbours
    check(
        "const ALPHA_VALUE: Int = 1;\n/* a longer note here */ const B: Int = ALPHA_VALUE + ALPHA_VALUE + ALPHA_VALUE + ALPHA_VALUE + ALPHA_VALUE;\nconst C: Int = 2;",
        expect![[r#"
            const ALPHA_VALUE: Int = 1;

            /* a longer note here */ const B: Int = ALPHA_VALUE
                + ALPHA_VALUE
                + ALPHA_VALUE
                + ALPHA_VALUE
                + ALPHA_VALUE;

            const C: Int = 2;
        "#]],
    );
    // So do attributes followed by an inline comment, which keeps the item on their line
    check(
        "const A: Int = 1;\n#[allow(unused_constant)] /* c */ const B: Int = ALPHA_VALUE + ALPHA_VALUE + ALPHA_VALUE + ALPHA_VALUE;\nconst C: Int = 2;",
        expect![[r#"
            const A: Int = 1;

            #[allow(unused_constant)] /* c */ const B: Int = ALPHA_VALUE
                + ALPHA_VALUE
                + ALPHA_VALUE
                + ALPHA_VALUE;

            const C: Int = 2;
        "#]],
    );
    // The first item in the file is measured the same way
    check(
        "/* a longer note here */ const B: Int = ALPHA_VALUE + ALPHA_VALUE + ALPHA_VALUE + ALPHA_VALUE + ALPHA_VALUE;\nconst C: Int = 2;",
        expect![[r#"
            /* a longer note here */ const B: Int = ALPHA_VALUE
                + ALPHA_VALUE
                + ALPHA_VALUE
                + ALPHA_VALUE
                + ALPHA_VALUE;

            const C: Int = 2;
        "#]],
    );
    // The same for type aliases
    check(
        "type A = Int;\n/* a longer note here */ type B = first_long_type_name | second_long_type_name | third_long_type_name | fourth;\ntype C = Int;",
        expect![[r#"
            type A = Int;

            /* a longer note here */ type B = first_long_type_name
                | second_long_type_name
                | third_long_type_name
                | fourth;

            type C = Int;
        "#]],
    );
}

#[test]
fn compact_groups_keep_items_that_fit_after_what_comes_before_them() {
    // Items that still fit on one line after a block comment or attributes stay in the group
    check(
        "const A: Int = 1;\n/* note */ const B: Int = 2;\n#[allow(unused_constant)] /* c */ const C: Int = 3;\nconst D: Int = 4;",
        expect![[r#"
            const A: Int = 1;
            /* note */ const B: Int = 2;
            #[allow(unused_constant)] /* c */ const C: Int = 3;
            const D: Int = 4;
        "#]],
    );
    // An item that fits exactly after the comment before it stays in the group, and one more
    // character makes it wrap
    check(
        "const A: Int = 1;\n/* nn */ const B: Int = ALPHA_VALUE + ALPHA_VALUE + ALPHA_VALUE + ALPHA_VALUE + ALPHA_VALUE + ALPHA;\nconst C: Int = 2;\n/* nnn */ const D: Int = ALPHA_VALUE + ALPHA_VALUE + ALPHA_VALUE + ALPHA_VALUE + ALPHA_VALUE + ALPHA;\nconst E: Int = 3;",
        expect![[r#"
            const A: Int = 1;
            /* nn */ const B: Int = ALPHA_VALUE + ALPHA_VALUE + ALPHA_VALUE + ALPHA_VALUE + ALPHA_VALUE + ALPHA;
            const C: Int = 2;

            /* nnn */ const D: Int = ALPHA_VALUE
                + ALPHA_VALUE
                + ALPHA_VALUE
                + ALPHA_VALUE
                + ALPHA_VALUE
                + ALPHA;

            const E: Int = 3;
        "#]],
    );
    // Comments and attributes on lines of their own don't count, even when the item only just fits
    check(
        "const A: Int = 1;\n/* a longer note here */\nconst BBBB: Int = ALPHA_VALUE + ALPHA_VALUE + ALPHA_VALUE + ALPHA_VALUE + ALPHA_VALUE + ALPHA_VALUE;\n// a line comment\n#[allow(unused_constant)]\nconst CCCC: Int = ALPHA_VALUE + ALPHA_VALUE + ALPHA_VALUE + ALPHA_VALUE + ALPHA_VALUE + ALPHA_VALUE;\nconst D: Int = 2;",
        expect![[r#"
            const A: Int = 1;
            /* a longer note here */
            const BBBB: Int = ALPHA_VALUE + ALPHA_VALUE + ALPHA_VALUE + ALPHA_VALUE + ALPHA_VALUE + ALPHA_VALUE;
            // a line comment
            #[allow(unused_constant)]
            const CCCC: Int = ALPHA_VALUE + ALPHA_VALUE + ALPHA_VALUE + ALPHA_VALUE + ALPHA_VALUE + ALPHA_VALUE;
            const D: Int = 2;
        "#]],
    );
}

#[test]
fn comments_before_a_removed_trailing_comma_format_idempotently() {
    check(
        "fn f() {\n    S {\n        a: 1,\n        b: 2 /* c */ ,\n    }\n}",
        expect![[r#"
            fn f() {
                S { a: 1, b: 2 /* c */ }
            }
        "#]],
    );
    // In a call, the comment is followed by a space, as it is before a closing parenthesis
    // without a comma
    check(
        "fn f() {\n    g(\n        1,\n        2 /* c */ ,\n    );\n}",
        expect![[r#"
            fn f() {
                g(1, 2 /* c */ );
            }
        "#]],
    );
    // When the list is broken, the comma comes right after the comment
    check(
        "fn f() {\n    S {\n        a: first_long_value_name,\n        b: second_long_value_name /* a much longer comment that wraps the struct */ ,\n    }\n}",
        expect![[r#"
            fn f() {
                S {
                    a: first_long_value_name,
                    b: second_long_value_name /* a much longer comment that wraps the struct */,
                }
            }
        "#]],
    );
    // A line comment before the comma still ends its line
    check(
        "fn f() {\n    S {\n        a: 1,\n        b: 2 // c\n        ,\n    }\n}",
        expect![[r#"
            fn f() {
                S {
                    a: 1,
                    b: 2 // c
                    ,
                }
            }
        "#]],
    );
}

#[test]
fn struct_field_forms() {
    check(
        "struct Example<T>{opcode=42,value:T,optional:T=nil,...rest:Any=nil}",
        expect![[r#"
            struct Example<T> {
                opcode = 42,
                value: T,
                optional: T = nil,
                ...rest: Any = nil,
            }
        "#]],
    );
}

#[test]
fn enum_forms() {
    check(
        "enum Json<T>{Null,Bool{value:Bool},Neg=-1,Flags=0b1,Spread=3{...rest:T},Empty{}}enum None{}",
        expect![[r#"
            enum Json<T> {
                Null,
                Bool { value: Bool },
                Neg = -1,
                Flags = 0b1,
                Spread = 3 { ...rest: T },
                Empty {},
            }

            enum None {}
        "#]],
    );
}

#[test]
fn long_enum_variant_breaks_fields() {
    check(
        "enum Big{Variant=10{first_field_name:Int,second_field_name:Bytes32,third_field_name:List<Int>,fourth:Int}}",
        expect![[r#"
            enum Big {
                Variant = 10 {
                    first_field_name: Int,
                    second_field_name: Bytes32,
                    third_field_name: List<Int>,
                    fourth: Int,
                },
            }
        "#]],
    );
}

#[test]
fn statement_forms() {
    check(
        r#"fn statements(value:Int){inline let cached:Int=value;let declared:Int;let inferred=value;inline if value>0{debug value;}assert value!=0;raise "problem";raise;return value;return;value;}"#,
        expect![[r#"
            fn statements(value: Int) {
                inline let cached: Int = value;
                let declared: Int;
                let inferred = value;
                inline if value > 0 {
                    debug value;
                }
                assert value != 0;
                raise "problem";
                raise;
                return value;
                return;
                value;
            }
        "#]],
    );
}

#[test]
fn literal_path_and_prefix_expressions() {
    check(
        r#"fn expressions(){42;0xff;0b1010;0o755;"text";true;false;nil;::root::value;super::value;!~+-42;}"#,
        expect![[r#"
            fn expressions() {
                42;
                0xff;
                0b1010;
                0o755;
                "text";
                true;
                false;
                nil;
                ::root::value;
                super::value;
                !~+-42;
            }
        "#]],
    );
}

#[test]
fn collection_and_struct_expressions() {
    check(
        "fn expressions(){(first);(first,second,);[];[first,...rest,];Example{};Example{first,second:value,};{let value=1;value};const{1}}",
        expect![[r#"
            fn expressions() {
                (first);
                (first, second);
                [];
                [first, ...rest];
                Example {};
                Example { first, second: value };
                {
                    let value = 1;
                    value
                };
                const { 1 }
            }
        "#]],
    );
}

#[test]
fn expression_blocks_stay_compact_when_their_expression_fits() {
    check(
        "fn main(){const{1};{2}}",
        expect![[r#"
            fn main() {
                const { 1 };
                { 2 }
            }
        "#]],
    );
}

#[test]
fn expression_blocks_are_vertical_around_wrapped_binary_chains() {
    let options = FormatOptions {
        max_width: 32,
        ..FormatOptions::default()
    };
    let output = format_source(
        "fn main(){const{first_long_value+second_long_value+third_long_value}}",
        &options,
    )
    .unwrap();
    expect![[r#"
        fn main() {
            const {
                first_long_value
                    + second_long_value
                    + third_long_value
            }
        }
    "#]]
    .assert_eq(&output);
    assert_eq!(format_source(&output, &options).unwrap(), output);
}

#[test]
fn standalone_expression_blocks_are_vertical_around_binary_chains() {
    let options = FormatOptions {
        max_width: 32,
        ..FormatOptions::default()
    };
    let output = format_source(
        "fn main(){{first_long_value+second_long_value+third_long_value}}",
        &options,
    )
    .unwrap();
    expect![[r#"
        fn main() {
            {
                first_long_value
                    + second_long_value
                    + third_long_value
            }
        }
    "#]]
    .assert_eq(&output);
    assert_eq!(format_source(&output, &options).unwrap(), output);
}

#[test]
fn binary_expression_blocks_obey_the_full_width_boundary() {
    let exact = FormatOptions {
        max_width: 28,
        ..FormatOptions::default()
    };
    let flat = format_source("fn main(){const{first+second}}", &exact).unwrap();
    expect![[r#"
        fn main() {
            const { first + second }
        }
    "#]]
    .assert_eq(&flat);

    let narrow = FormatOptions {
        max_width: 27,
        ..FormatOptions::default()
    };
    let vertical = format_source("fn main(){const{first+second}}", &narrow).unwrap();
    expect![[r#"
        fn main() {
            const {
                first + second
            }
        }
    "#]]
    .assert_eq(&vertical);
    assert_eq!(format_source(&vertical, &narrow).unwrap(), vertical);
}

#[test]
fn flat_calls_remain_flat() {
    check(
        "fn main(){func(a,b)}",
        expect![[r#"
            fn main() {
                func(a, b)
            }
        "#]],
    );
}

#[test]
fn binary_call_arguments_use_vertical_single_expression_layout() {
    let options = FormatOptions {
        max_width: 32,
        ..FormatOptions::default()
    };
    let output = format_source(
        "fn main(){consume(first_long_value+second_long_value+third_long_value,)}",
        &options,
    )
    .unwrap();
    expect![[r#"
        fn main() {
            consume(
                first_long_value
                    + second_long_value
                    + third_long_value,
            )
        }
    "#]]
    .assert_eq(&output);
    assert_eq!(format_source(&output, &options).unwrap(), output);
}

#[test]
fn one_argument_outer_calls_fill_before_broken_inner_lists() {
    let options = FormatOptions {
        max_width: 30,
        ..FormatOptions::default()
    };
    let output = format_source(
        "fn main(){outer(inner(first_long_value,second_long_value),)}",
        &options,
    )
    .unwrap();
    expect![[r#"
        fn main() {
            outer(inner(
                first_long_value,
                second_long_value,
            ))
        }
    "#]]
    .assert_eq(&output);
    assert_eq!(format_source(&output, &options).unwrap(), output);
}

#[test]
fn one_argument_call_hugging_recurses_through_wrappers() {
    let options = FormatOptions {
        max_width: 30,
        ..FormatOptions::default()
    };
    let output = format_source(
        "fn main(){func({const{(first_operand,second_operand)}})}",
        &options,
    )
    .unwrap();
    expect![[r#"
        fn main() {
            func({ const { (
                first_operand,
                second_operand,
            ) } })
        }
    "#]]
    .assert_eq(&output);
    assert_eq!(format_source(&output, &options).unwrap(), output);
}

#[test]
fn binary_inside_hugged_call_wrapper_breaks_at_inner_call() {
    let options = FormatOptions {
        max_width: 32,
        ..FormatOptions::default()
    };
    let output = format_source(
        "fn main(){outer(inner(first_long_value+second_long_value+third_long_value),)}",
        &options,
    )
    .unwrap();
    expect![[r#"
        fn main() {
            outer(inner(
                first_long_value
                    + second_long_value
                    + third_long_value,
            ))
        }
    "#]]
    .assert_eq(&output);
    assert_eq!(format_source(&output, &options).unwrap(), output);
}

#[test]
fn single_argument_comments_force_vertical_layout_with_comma() {
    let options = FormatOptions {
        max_width: 32,
        ..FormatOptions::default()
    };
    let output = format_source(
        "fn main(){outer(/* note */ first_long_value+second_long_value)}",
        &options,
    )
    .unwrap();
    expect![[r#"
        fn main() {
            outer(
                /* note */ first_long_value
                    + second_long_value,
            )
        }
    "#]]
    .assert_eq(&output);
    assert_eq!(format_source(&output, &options).unwrap(), output);
}

#[test]
fn call_hugging_obeys_exact_width_boundary() {
    let exact = FormatOptions {
        max_width: 25,
        ..FormatOptions::default()
    };
    let flat = format_source("fn main(){outer(inner(a,b,c))}", &exact).unwrap();
    expect![[r#"
        fn main() {
            outer(inner(a, b, c))
        }
    "#]]
    .assert_eq(&flat);

    let narrow = FormatOptions {
        max_width: 24,
        ..FormatOptions::default()
    };
    let broken = format_source("fn main(){outer(inner(a,b,c))}", &narrow).unwrap();
    expect![[r#"
        fn main() {
            outer(inner(
                a,
                b,
                c,
            ))
        }
    "#]]
    .assert_eq(&broken);
    assert_eq!(format_source(&broken, &narrow).unwrap(), broken);
}

#[test]
fn multiple_arguments_keep_fully_broken_list_layout() {
    let options = FormatOptions {
        max_width: 24,
        ..FormatOptions::default()
    };
    let output = format_source(
        "fn main(){outer(first_long_value,second_long_value)}",
        &options,
    )
    .unwrap();
    expect![[r#"
        fn main() {
            outer(
                first_long_value,
                second_long_value,
            )
        }
    "#]]
    .assert_eq(&output);
    assert_eq!(format_source(&output, &options).unwrap(), output);
}

#[test]
fn const_blocks_with_comments_or_statements_remain_blocks() {
    check(
        "fn main(){const{// explain\n1};const{let value=1;value}}",
        expect![[r#"
            fn main() {
                const {
                    // explain
                    1
                };
                const {
                    let value = 1;
                    value
                }
            }
        "#]],
    );
}

#[test]
fn fill_layout_obeys_exact_width_and_custom_indentation() {
    let exact = FormatOptions {
        max_width: 17,
        indent_width: 2,
        ..FormatOptions::default()
    };
    let flat = format_source("fn main(){const{12345}}", &exact).unwrap();
    expect![[r#"
        fn main() {
          const { 12345 }
        }
    "#]]
    .assert_eq(&flat);

    let narrow = FormatOptions {
        max_width: 14,
        indent_width: 2,
        ..FormatOptions::default()
    };
    let broken = format_source("fn main(){const{12345}}", &narrow).unwrap();
    expect![[r#"
        fn main() {
          const {
            12345
          }
        }
    "#]]
    .assert_eq(&broken);
    assert_eq!(format_source(&broken, &narrow).unwrap(), broken);
}

#[test]
fn calls_generics_spreads_and_postfix_expressions() {
    check(
        "fn expressions(value:Int,rest:List<Int>){::factory::make::<Int>(value,...rest,);value.field.next;value as Int;value is Int}",
        expect![[r#"
            fn expressions(value: Int, rest: List<Int>) {
                ::factory::make::<Int>(value, ...rest);
                value.field.next;
                value as Int;
                value is Int
            }
        "#]],
    );
}

#[test]
fn lambda_and_conditional_expression_forms() {
    check(
        "fn expressions(value:Int){let identity=fn<T>(item:T):T=>item;let pair=fn(...[first,...rest])=>(first,rest);let result=if value>0{1}else if value<0{-1}else{0};result}",
        expect![[r#"
            fn expressions(value: Int) {
                let identity = fn<T>(item: T): T => item;
                let pair = fn(...[first, ...rest]) => (first, rest);
                let result = if value > 0 {
                    1
                } else if value < 0 {
                    -1
                } else {
                    0
                };
                result
            }
        "#]],
    );
}

#[test]
fn short_conditional_expression_blocks_stay_flat() {
    let source = "fn main(){let value=inline if condition{first}else{second};}";
    let exact = FormatOptions {
        max_width: 62,
        ..FormatOptions::default()
    };
    let flat = format_source(source, &exact).unwrap();
    expect![[r#"
        fn main() {
            let value = inline if condition { first } else { second };
        }
    "#]]
    .assert_eq(&flat);
    assert_eq!(format_source(&flat, &exact).unwrap(), flat);
}

#[test]
fn type_forms() {
    check(
        r#"type Paths=::root::Type<super::Value>;type Literals=42|"text"|true|nil;type Group=(Int);type Pair=(Int,String,);type List=[Int,...String,];type Callback=fn<T>(value:T,...rest:[T])->T;"#,
        expect![[r#"
            type Paths = ::root::Type<super::Value>;
            type Literals = 42 | "text" | true | nil;
            type Group = (Int);
            type Pair = (Int, String);
            type List = [Int, ...String];
            type Callback = fn<T>(value: T, ...rest: [T]) -> T;
        "#]],
    );
}

#[test]
fn binding_forms() {
    check(
        "fn bindings((left,right,):(Int,Int),...[first,...rest]:[Int,...Int],{name:alias,...remaining}:Any){let (a,b,)=(left,right);let [head,...tail]=[first,...rest];let {value:renamed,...others}=remaining;renamed}",
        expect![[r#"
            fn bindings(
                (left, right): (Int, Int),
                ...[first, ...rest]: [Int, ...Int],
                { name: alias, ...remaining }: Any,
            ) {
                let (a, b) = (left, right);
                let [head, ...tail] = [first, ...rest];
                let { value: renamed, ...others } = remaining;
                renamed
            }
        "#]],
    );
}

#[test]
fn every_binary_operator_has_canonical_spacing() {
    check(
        "fn operators(a:Int,b:Int){a||b;a&&b;a==b;a!=b;a<b;a>b;a<=b;a>=b;a|b;a^b;a&b;a<<b;a>>b;a>>>b;a+b;a-b;a*b;a/b;a%b}",
        expect![[r#"
            fn operators(a: Int, b: Int) {
                a || b;
                a && b;
                a == b;
                a != b;
                a < b;
                a > b;
                a <= b;
                a >= b;
                a | b;
                a ^ b;
                a & b;
                a << b;
                a >> b;
                a >>> b;
                a + b;
                a - b;
                a * b;
                a / b;
                a % b
            }
        "#]],
    );
}

#[test]
fn comments_on_both_sides_of_a_removed_trailing_comma_are_kept() {
    check(
        "struct Item<T /* a */, /* b */>{value:T,}fn example<T /* a */, /* b */>(value:T /* a */, /* b */)->(T,T /* a */, /* b */){let pair=(value,value /* a */, /* b */);let list=[value /* a */ /* b */, /* c */ /* d */];let item=Item{value:value /* a */, /* b */};consume::<T /* a */, /* b */>(pair,list,item /* a */, /* b */)}",
        expect![[r#"
            struct Item<T /* a */ /* b */ > {
                value: T,
            }

            fn example<T /* a */ /* b */ >(value: T /* a */ /* b */ ) -> (T, T /* a */ /* b */ ) {
                let pair = (value, value /* a */ /* b */ );
                let list = [value /* a */ /* b */ /* c */ /* d */ ];
                let item = Item { value: value /* a */ /* b */ };
                consume::<T /* a */ /* b */ >(pair, list, item /* a */ /* b */ )
            }
        "#]],
    );

    // They're also kept when the list is broken, on either side of its comma
    check(
        "fn example() {\n    consume(\n        1,\n        2 /* a */, /* b */\n    )\n}",
        expect![[r#"
            fn example() {
                consume(
                    1,
                    2 /* a */, /* b */
                )
            }
        "#]],
    );
}

#[test]
fn flat_trailing_commas_are_removed_everywhere() {
    check(
        "struct Item<T,>{value:T,}fn example<T,>(value:T,)->(T,T,){let pair=(value,value,);let list=[value,];let item=Item{value:value,};consume::<T,>(pair,list,item,)}",
        expect![[r#"
            struct Item<T> {
                value: T,
            }

            fn example<T>(value: T) -> (T, T) {
                let pair = (value, value);
                let list = [value];
                let item = Item { value: value };
                consume::<T>(pair, list, item)
            }
        "#]],
    );
}

#[test]
fn broken_lists_add_trailing_commas_everywhere() {
    let options = FormatOptions {
        max_width: 28,
        ..FormatOptions::default()
    };
    let output = format_source(
        "struct LongStruct<T>{first:FirstLongType,second:SecondLongType}fn call(first:FirstLongType,second:SecondLongType){LongStruct::<FirstLongType>{first:first,second:second};consume(first,second);[first,second]}",
        &options,
    )
    .unwrap();
    expect![[r#"
        struct LongStruct<T> {
            first: FirstLongType,
            second: SecondLongType,
        }

        fn call(
            first: FirstLongType,
            second: SecondLongType,
        ) {
            LongStruct::<
                FirstLongType,
            > {
                first: first,
                second: second,
            };
            consume(first, second);
            [first, second]
        }
    "#]]
    .assert_eq(&output);
    assert_eq!(format_source(&output, &options).unwrap(), output);
}

#[test]
fn custom_indentation_width_is_applied_consistently() {
    let options = FormatOptions {
        max_width: 24,
        indent_width: 2,
        ..FormatOptions::default()
    };
    let output = format_source(
        "fn main(){if first_condition&&second_condition{let values=[first_condition,second_condition];values}}",
        &options,
    )
    .unwrap();
    expect![[r#"
        fn main() {
          if first_condition
            && second_condition
          {
            let values = [
              first_condition,
              second_condition,
            ];
            values
          }
        }
    "#]]
    .assert_eq(&output);
    assert_eq!(format_source(&output, &options).unwrap(), output);
}

#[test]
fn empty_constructs_are_compact() {
    check(
        "mod empty{}struct Unit{}fn noop(){}fn values(){empty();[];Unit{};{}}",
        expect![[r#"
            mod empty {}

            struct Unit {}

            fn noop() {}

            fn values() {
                empty();
                [];
                Unit {};
                {}
            }
        "#]],
    );
}

#[test]
fn operator_precedence_and_grouping_are_preserved() {
    check(
        "fn precedence(a:Int,b:Int,c:Int,d:Int){a+b*c<<d&a^b|c==d&&a||b;(a+b)*(c-d);a-(b-c);a/(b*c)}",
        expect![[r#"
            fn precedence(a: Int, b: Int, c: Int, d: Int) {
                a + b * c << d & a ^ b | c == d && a || b;
                (a + b) * (c - d);
                a - (b - c);
                a / (b * c)
            }
        "#]],
    );
}

#[test]
fn comparison_operator_wrap_matrix() {
    let options = FormatOptions {
        max_width: 27,
        ..FormatOptions::default()
    };
    let output = format_source(
        "fn compare(){first_long_value==second_long_value;first_long_value!=second_long_value;first_long_value<=second_long_value;first_long_value>=second_long_value}",
        &options,
    )
    .unwrap();
    expect![[r#"
        fn compare() {
            first_long_value
                == second_long_value;
            first_long_value
                != second_long_value;
            first_long_value
                <= second_long_value;
            first_long_value
                >= second_long_value
        }
    "#]]
    .assert_eq(&output);
    assert_eq!(format_source(&output, &options).unwrap(), output);
}

#[test]
fn long_types_and_bindings_break_consistently() {
    let options = FormatOptions {
        max_width: 36,
        ..FormatOptions::default()
    };
    let output = format_source(
        "fn destructure({first:first_alias,second:second_alias,...remaining}:VeryLongContainerType)->fn(first:FirstLongType,second:SecondLongType)->VeryLongResultType{first_alias}",
        &options,
    )
    .unwrap();
    expect![[r#"
        fn destructure(
            {
                first: first_alias,
                second: second_alias,
                ...remaining,
            }: VeryLongContainerType,
        ) -> fn(
            first: FirstLongType,
            second: SecondLongType,
        ) -> VeryLongResultType {
            first_alias
        }
    "#]]
    .assert_eq(&output);
    assert_eq!(format_source(&output, &options).unwrap(), output);
}

#[test]
fn malformed_input_matrix_is_rejected() {
    for source in [
        "fn",
        "fn main(",
        "fn main(){",
        "const VALUE:",
        "type Value =",
        "struct Value { field: }",
        "import root::{value",
        "fn main(){let = 1;}",
    ] {
        assert!(
            matches!(
                format_source(source, &FormatOptions::default()),
                Err(FormatError::Parse { .. })
            ),
            "expected parse error for {source:?}"
        );
    }
}

#[test]
fn very_narrow_width_still_produces_valid_idempotent_output() {
    let options = FormatOptions {
        max_width: 8,
        indent_width: 2,
        ..FormatOptions::default()
    };
    let output = format_source(
        "fn main(value:LongType)->LongType{consume(value,value)}",
        &options,
    )
    .unwrap();
    expect![[r#"
        fn main(
          value: LongType,
        ) -> LongType {
          consume(
            value,
            value,
          )
        }
    "#]]
    .assert_eq(&output);
    assert_eq!(format_source(&output, &options).unwrap(), output);
}

#[test]
fn nested_generics_and_shift_operators_remain_unambiguous() {
    check(
        "type Nested=Outer<Middle<Inner<Int>>>;fn main(value:Int){build::<Outer<Inner<Int>>>(value);value>>2;value>>>3}",
        expect![[r#"
            type Nested = Outer<Middle<Inner<Int>>>;

            fn main(value: Int) {
                build::<Outer<Inner<Int>>>(value);
                value >> 2;
                value >>> 3
            }
        "#]],
    );
}

#[test]
fn match_expressions() {
    check(
        "fn main(x:Int|nil)->Int{let y=match x{nil=>0,Int=>{let z=x+1;z}};match {y}{0|1=>y,_=>{y}}}",
        expect![[r#"
            fn main(x: Int | nil) -> Int {
                let y = match x {
                    nil => 0,
                    Int => {
                        let z = x + 1;
                        z
                    }
                };
                match { y } {
                    0 | 1 => y,
                    _ => { y }
                }
            }
        "#]],
    );
}

#[test]
fn match_arm_comments() {
    check(
        "fn main(x: Int | nil) -> Int {\n    match x {\n        // none\n        nil => 0, // zero\n        /* rest */ _ => x,\n    }\n}\n",
        expect![[r#"
            fn main(x: Int | nil) -> Int {
                match x {
                    // none
                    nil => 0, // zero
                    /* rest */ _ => x,
                }
            }
        "#]],
    );
}

#[test]
fn block_like_statements() {
    check(
        "fn main(x: Int | nil, b: Bool) -> Int {\n    match x { nil => { return 0; } Int => {} }\n    if b { debug x; } else if x > 1 { return 1; } else { raise; }\n    match x { 1 => { return 1; } _ => {} };\n    x\n}\n",
        expect![[r#"
            fn main(x: Int | nil, b: Bool) -> Int {
                match x {
                    nil => {
                        return 0;
                    }
                    Int => {}
                }
                if b {
                    debug x;
                } else if x > 1 {
                    return 1;
                } else {
                    raise;
                }
                match x {
                    1 => {
                        return 1;
                    }
                    _ => {}
                };
                x
            }
        "#]],
    );
}

#[test]
fn inline_match_expressions() {
    check(
        "fn main(x: Int | nil) -> Int {\n    let y = inline   match x { nil => 0, Int => 1 };\n    match x { nil => inline match y { 0 => 1, _ => 2 }, Int => 3 }\n}\n",
        expect![[r#"
            fn main(x: Int | nil) -> Int {
                let y = inline match x {
                    nil => 0,
                    Int => 1,
                };
                match x {
                    nil => inline match y {
                        0 => 1,
                        _ => 2,
                    }
                    Int => 3,
                }
            }
        "#]],
    );
}

#[test]
fn match_commas_after_braces_are_removed() {
    check(
        "fn main(x: Int | nil, b: Bool) -> Int {\n    let y = match x {\n        nil => { 0 },\n        Int => {\n            let z = x + 1;\n            z\n        }, // after\n    };\n    let w = match b { true => if y > 0 { 1 } else { 2 } false => match x { nil => 0, _ => 1 } };\n    match x {\n        nil => {\n            1\n        } // comment\n        // own line\n        Int => x\n    }\n}\n",
        expect![[r#"
            fn main(x: Int | nil, b: Bool) -> Int {
                let y = match x {
                    nil => { 0 }
                    Int => {
                        let z = x + 1;
                        z
                    } // after
                };
                let w = match b {
                    true => if y > 0 {
                        1
                    } else {
                        2
                    }
                    false => match x {
                        nil => 0,
                        _ => 1,
                    }
                };
                match x {
                    nil => { 1 } // comment
                    // own line
                    Int => x,
                }
            }
        "#]],
    );
}

#[test]
fn match_commas_after_comments_are_kept() {
    check(
        "fn main(x: Int | nil) -> Int {\n    match x {\n        nil => { 1 } /* c1 */ , // c2\n        Int => { 2 } // c3\n        ,\n    }\n}\n",
        expect![[r#"
            fn main(x: Int | nil) -> Int {
                match x {
                    nil => { 1 } /* c1 */ , // c2
                    Int => { 2 } // c3
                    ,
                }
            }
        "#]],
    );
}

#[test]
fn assert_message_stays_on_the_line_if_it_fits() {
    let output = format_source(
        "fn main(){assert a>b  ,  \"a must be larger\";assert a,[a,b];assert a;}",
        &FormatOptions::default(),
    )
    .unwrap();
    expect![[r#"
        fn main() {
            assert a > b, "a must be larger";
            assert a, [a, b];
            assert a;
        }
    "#]]
    .assert_eq(&output);
    assert_eq!(
        format_source(&output, &FormatOptions::default()).unwrap(),
        output
    );
}

#[test]
fn assert_message_moves_to_its_own_line_before_the_condition_breaks() {
    let options = FormatOptions {
        max_width: 40,
        ..FormatOptions::default()
    };
    let output = format_source(
        "fn main(){assert first_value>second_value,\"first must be larger\";\
         assert first_value>second_value,[\"first must be larger\",first_value,second_value];\
         assert value==first_value+second_value+third_value,\"the values must add up\";\
         assert check(first_value,second_value,third_value,fourth_value),\"message\"+other;}",
        &options,
    )
    .unwrap();
    expect![[r#"
        fn main() {
            assert first_value > second_value,
                "first must be larger";
            assert first_value > second_value,
                [
                    "first must be larger",
                    first_value,
                    second_value,
                ];
            assert value == first_value
                + second_value
                + third_value,
                "the values must add up";
            assert check(
                first_value,
                second_value,
                third_value,
                fourth_value,
            ),
                "message" + other;
        }
    "#]]
    .assert_eq(&output);
    assert_eq!(format_source(&output, &options).unwrap(), output);
}

#[test]
fn assert_message_keeps_its_comments() {
    let output = format_source(
        "fn main(){assert a>b, // why\n\"larger\";assert a,\n// own line\n\"a\";assert a /* x */ , /* y */ \"a\" /* z */ ;#[allow(unused)] assert a,b;}",
        &FormatOptions::default(),
    )
    .unwrap();
    expect![[r#"
        fn main() {
            assert a > b, // why
                "larger";
            assert a,
                // own line
                "a";
            assert a /* x */ , /* y */ "a" /* z */ ;
            #[allow(unused)]
            assert a, b;
        }
    "#]]
    .assert_eq(&output);
    assert_eq!(
        format_source(&output, &FormatOptions::default()).unwrap(),
        output
    );
}

#[test]
fn for_expressions() {
    check(
        r"fn main(conditions: List<Condition>, target_puzzle_hash: Bytes32, xs: List<Int>) -> Any {
    let a = for c in conditions if c is CreateCoin { c };
    let b = for   x in xs {x+1};
    let total = for c in conditions fold sum = 0 { if c is CreateCoin { sum + c.amount } else { sum } };
    let wrapped = for coin in conditions if coin is CreateCoin { CreateCoin { puzzle_hash: coin.puzzle_hash, amount: coin.amount, memos: coin.memos } };
    let payments_to_target = for c in conditions if c is CreateCoin && c.puzzle_hash == target_puzzle_hash && c.amount > 0 { c.amount + 100000 };
    let typed = for x in xs fold rest : List<Int> = nil { [x, ...rest] };
    for x in xs { assert x > 0; }
    for x in xs { f(x) };
    [a, b, ...for x in xs { x }]
}
",
        expect![[r#"
            fn main(conditions: List<Condition>, target_puzzle_hash: Bytes32, xs: List<Int>) -> Any {
                let a = for c in conditions if c is CreateCoin { c };
                let b = for x in xs { x + 1 };
                let total = for c in conditions fold sum = 0 {
                    if c is CreateCoin {
                        sum + c.amount
                    } else {
                        sum
                    }
                };
                let wrapped = for coin in conditions if coin is CreateCoin {
                    CreateCoin { puzzle_hash: coin.puzzle_hash, amount: coin.amount, memos: coin.memos }
                };
                let payments_to_target = for c in conditions
                    if c is CreateCoin && c.puzzle_hash == target_puzzle_hash && c.amount > 0
                {
                    c.amount + 100000
                };
                let typed = for x in xs fold rest: List<Int> = nil { [x, ...rest] };
                for x in xs {
                    assert x > 0;
                }
                for x in xs { f(x) };
                [a, b, ...for x in xs { x }]
            }
        "#]],
    );
}

/// The `,` between the lists of a `for`, and between the item and what's left of its list, is
/// followed by a space, and the comments around it are kept.
#[test]
fn for_headers() {
    check(
        r"fn main(xs: List<Int>, ys: List<Int>) -> Any {
    let a = for a in xs,b in ys {a+b};
    let b = for   x ,  rest in xs { x + length(rest) };
    let c = for (a,b) , [...rest] in pairs  ,  { x, y },more in points if a>x fold sum:Int=0 { sum+a+b+x+y };
    for a,r in xs,b in ys { assert a > b; }
    let d = for a /* item */ , /* rest */ r in xs /* first */ , /* second */ b in ys { a + b };
    [...for a in xs, b in ys { a + b }, 1]
}
",
        expect![[r#"
            fn main(xs: List<Int>, ys: List<Int>) -> Any {
                let a = for a in xs, b in ys { a + b };
                let b = for x, rest in xs { x + length(rest) };
                let c = for (a, b), [...rest] in pairs, { x, y }, more in points if a > x fold sum: Int = 0 {
                    sum + a + b + x + y
                };
                for a, r in xs, b in ys {
                    assert a > b;
                }
                let d = for a /* item */ , /* rest */ r in xs /* first */ , /* second */ b in ys { a + b };
                [...for a in xs, b in ys { a + b }, 1]
            }
        "#]],
    );
}

/// A header that doesn't fit on one line with the `{` of the body has its filter and its fold
/// on lines of their own, and the `{` on a line of its own. The lists stay on the line of the
/// `for` if they fit on it together.
#[test]
fn long_for_headers() {
    check(
        r"fn main(coins: List<Coin>, amounts: List<Int>, minimum: Int, expected: Bytes32) -> Int {
    let fits = for coin in coins if coin.amount > minimum fold total = 0 { total + coin.amount };
    let body_breaks = for coin in coins, amount in amounts if coin.amount > minimum fold total = 0 { let doubled = amount * 2; total + doubled };
    let filter_and_fold = for coin in coins if coin.amount > minimum && coin.puzzle_hash == expected fold total = 0 { total + coin.amount };
    let filter = for coin in coins if coin.amount > minimum && coin.puzzle_hash == expected && coin.amount < 1000 { coin.amount + 100000 };
    let long_filter = for coin in coins if coin.amount > minimum && coin.puzzle_hash == expected && coin.amount < 1000000000 && coin.parent_coin_info != expected fold total = 0 { total + coin.amount };
    let fold = for coin in coins fold total: Int = some_function_with_a_long_name(coins, minimum, expected, amounts) { total + coin.amount };
    let long_fold = for coin in coins if coin.amount > minimum fold total = coin.amount + minimum + expected + coin.amount + minimum + expected + coin.amount { total + coin.amount };
    let lists = for coin in coins, amount in amounts if coin.amount > minimum && coin.puzzle_hash == expected fold total = 0 { total + amount };
    let only_lists = for coin in coins, amount in amounts, other_amount in amounts, third_amount_in_the_list in amounts { coin.amount + amount };
    let long_lists = for coin, rest_of_the_coins in some_function_with_a_long_name(coins, minimum), amount, rest_of_the_amounts in another_function_with_a_long_name(amounts) if coin.amount > amount fold total = 0 { total + coin.amount };
    let empty = for coin in coins if coin.amount > minimum && coin.puzzle_hash == expected && coin.amount < 1000000000 {};
    fits + body_breaks
}
",
        expect![[r#"
            fn main(coins: List<Coin>, amounts: List<Int>, minimum: Int, expected: Bytes32) -> Int {
                let fits = for coin in coins if coin.amount > minimum fold total = 0 { total + coin.amount };
                let body_breaks = for coin in coins, amount in amounts if coin.amount > minimum fold total = 0 {
                    let doubled = amount * 2;
                    total + doubled
                };
                let filter_and_fold = for coin in coins
                    if coin.amount > minimum && coin.puzzle_hash == expected
                    fold total = 0
                {
                    total + coin.amount
                };
                let filter = for coin in coins
                    if coin.amount > minimum && coin.puzzle_hash == expected && coin.amount < 1000
                {
                    coin.amount + 100000
                };
                let long_filter = for coin in coins
                    if coin.amount > minimum
                        && coin.puzzle_hash == expected
                        && coin.amount < 1000000000
                        && coin.parent_coin_info != expected
                    fold total = 0
                {
                    total + coin.amount
                };
                let fold = for coin in coins
                    fold total: Int = some_function_with_a_long_name(coins, minimum, expected, amounts)
                {
                    total + coin.amount
                };
                let long_fold = for coin in coins
                    if coin.amount > minimum
                    fold total = coin.amount
                        + minimum
                        + expected
                        + coin.amount
                        + minimum
                        + expected
                        + coin.amount
                {
                    total + coin.amount
                };
                let lists = for coin in coins, amount in amounts
                    if coin.amount > minimum && coin.puzzle_hash == expected
                    fold total = 0
                {
                    total + amount
                };
                let only_lists = for coin in coins,
                    amount in amounts,
                    other_amount in amounts,
                    third_amount_in_the_list in amounts
                {
                    coin.amount + amount
                };
                let long_lists = for coin, rest_of_the_coins in some_function_with_a_long_name(coins, minimum),
                    amount, rest_of_the_amounts in another_function_with_a_long_name(amounts)
                    if coin.amount > amount
                    fold total = 0
                {
                    total + coin.amount
                };
                let empty = for coin in coins
                    if coin.amount > minimum && coin.puzzle_hash == expected && coin.amount < 1000000000
                {};
                fits + body_breaks
            }
        "#]],
    );
}

/// The same for a `for` that's a statement, an item of a list, an argument, and the value of
/// another `for`, each indented from where it starts.
#[test]
fn long_for_headers_in_other_expressions() {
    check(
        r"fn main(coins: List<Coin>, amounts: List<Int>, minimum: Int, expected: Bytes32) -> Int {
    for coin in coins, amount in amounts if coin.amount > minimum && coin.puzzle_hash == expected && amount > 0 { assert coin.amount == amount; }
    #[allow(unused_value)]
    for coin in coins, amount in amounts if coin.amount > minimum && coin.puzzle_hash == expected fold total = 0 { total + amount }
    let list = [1, ...for coin in coins, amount in amounts if coin.amount > minimum && coin.puzzle_hash == expected { coin.amount + amount }, 2];
    let argument = length(for coin in coins, amount in amounts if coin.amount > minimum && coin.puzzle_hash == expected { coin.amount + amount });
    let nested = for coin in coins if coin.amount > minimum { for amount in amounts if coin.amount > minimum && coin.puzzle_hash == expected && amount > 0 { amount } };
    let in_the_header = for coin in coins fold total = (for amount in amounts if amount > minimum && amount < 1000000 fold sum = 0 { sum + amount }) { total + coin.amount };
    let sum = 1 + (for coin in coins if coin.amount > minimum && coin.puzzle_hash == expected && coin.amount > 0 fold total = 0 { total + coin.amount });
    if (for coin in coins if coin.amount > minimum && coin.puzzle_hash == expected && coin.amount > 0 fold total = 0 { total + coin.amount }) > 0 { return 1; }
    0
}
",
        expect![[r#"
            fn main(coins: List<Coin>, amounts: List<Int>, minimum: Int, expected: Bytes32) -> Int {
                for coin in coins, amount in amounts
                    if coin.amount > minimum && coin.puzzle_hash == expected && amount > 0
                {
                    assert coin.amount == amount;
                }
                #[allow(unused_value)]
                for coin in coins, amount in amounts
                    if coin.amount > minimum && coin.puzzle_hash == expected
                    fold total = 0
                {
                    total + amount
                }
                let list = [
                    1,
                    ...for coin in coins, amount in amounts
                        if coin.amount > minimum && coin.puzzle_hash == expected
                    {
                        coin.amount + amount
                    },
                    2,
                ];
                let argument = length(
                    for coin in coins, amount in amounts
                        if coin.amount > minimum && coin.puzzle_hash == expected
                    {
                        coin.amount + amount
                    },
                );
                let nested = for coin in coins if coin.amount > minimum {
                    for amount in amounts
                        if coin.amount > minimum && coin.puzzle_hash == expected && amount > 0
                    {
                        amount
                    }
                };
                let in_the_header = for coin in coins
                    fold total = (
                        for amount in amounts if amount > minimum && amount < 1000000 fold sum = 0 {
                            sum + amount
                        }
                    )
                {
                    total + coin.amount
                };
                let sum = 1
                    + (
                        for coin in coins
                            if coin.amount > minimum && coin.puzzle_hash == expected && coin.amount > 0
                            fold total = 0
                        {
                            total + coin.amount
                        }
                    );
                if (
                    for coin in coins
                        if coin.amount > minimum && coin.puzzle_hash == expected && coin.amount > 0
                        fold total = 0
                    {
                        total + coin.amount
                    }
                ) > 0
                {
                    return 1;
                }
                0
            }
        "#]],
    );
}

/// A header with one list and nothing after it has no parts to put on lines of their own, so
/// it's formatted as before: its list breaks where it can.
#[test]
fn for_header_with_one_list() {
    check(
        r"fn main(coins: List<Coin>, amounts: List<Int>, minimum: Int, expected: Bytes32) -> Int {
    let call = for coin, rest in some_function_with_a_long_name(coins, minimum, expected, amounts, coins, minimum, expected) { coin.amount };
    for coin in coins.first + coins.rest + coins.first + coins.rest + coins.first + coins.rest + coins.first + coins.rest + coins.rest { assert coin.amount > 0; }
    for coin in coins.first + coins.rest { assert coin.amount > 0; }
    0
}
",
        expect![[r#"
            fn main(coins: List<Coin>, amounts: List<Int>, minimum: Int, expected: Bytes32) -> Int {
                let call = for coin, rest in some_function_with_a_long_name(
                    coins,
                    minimum,
                    expected,
                    amounts,
                    coins,
                    minimum,
                    expected,
                ) { coin.amount };
                for coin in coins.first
                    + coins.rest
                    + coins.first
                    + coins.rest
                    + coins.first
                    + coins.rest
                    + coins.first
                    + coins.rest
                    + coins.rest
                {
                    assert coin.amount > 0;
                }
                for coin in coins.first + coins.rest {
                    assert coin.amount > 0;
                }
                0
            }
        "#]],
    );
}

/// Comments in a header keep their places. A comment that ends its line breaks the header, and
/// the lines after it are indented. Blank lines in a header aren't kept.
#[test]
fn for_header_comments() {
    check(
        r"fn main(coins: List<Coin>, amounts: List<Int>, minimum: Int) -> Int {
    let a = for coin in coins // the coins
    if coin.amount > minimum // only large ones
    fold total = 0 // from nothing
    { total + coin.amount };
    let b = for coin in coins, // the coins
    amount in amounts
    // only large ones
    if coin.amount > minimum
    // before the body
    { amount };
    let c = for /* item */ coin /* in */ in coins /* list */ , /* next */ amount in amounts /* filter */ if amount > 0 /* fold */ fold total = 0 /* body */ { total };
    let d = for coin, // rest
    rest in coins, amount in amounts { amount };
    let e = for coin in coins

    if coin.amount > minimum

    fold total = 0

    { total + coin.amount };
    let f = for coin in coins if coin.amount > minimum fold total = 0 /* before the body of a header that is too long */ { total + coin.amount };
    a + b
}
",
        expect![[r#"
            fn main(coins: List<Coin>, amounts: List<Int>, minimum: Int) -> Int {
                let a = for coin in coins // the coins
                    if coin.amount > minimum // only large ones
                    fold total = 0 // from nothing
                {
                    total + coin.amount
                };
                let b = for coin in coins, // the coins
                    amount in amounts
                    // only large ones
                    if coin.amount > minimum
                    // before the body
                {
                    amount
                };
                let c = for /* item */ coin /* in */ in coins /* list */ , /* next */
                    amount in amounts /* filter */
                    if amount > 0 /* fold */
                    fold total = 0 /* body */
                {
                    total
                };
                let d = for coin, // rest
                    rest in coins,
                    amount in amounts
                {
                    amount
                };
                let e = for coin in coins if coin.amount > minimum fold total = 0 { total + coin.amount };
                let f = for coin in coins
                    if coin.amount > minimum
                    fold total = 0 /* before the body of a header that is too long */
                {
                    total + coin.amount
                };
                a + b
            }
        "#]],
    );
}

#[test]
fn long_for_headers_at_a_narrow_width() {
    let options = FormatOptions {
        max_width: 40,
        ..FormatOptions::default()
    };
    let output = format_source(
        "fn main(){let a=for coin in coins if coin.amount>minimum fold total=0{total+coin.amount};\
         let b=for coin in coins,amount in amounts{coin.amount+amount};\
         let c=for first_coin in first_coins,second_coin in second_coins{first_coin.amount};\
         let d=for coin in coins if coin.amount>minimum&&coin.puzzle_hash==expected{coin};\
         for coin in function_with_a_long_name(coins,minimum),amount in amounts if amount>0{assert amount>coin.amount;}}",
        &options,
    )
    .unwrap();
    expect![[r#"
        fn main() {
            let a = for coin in coins
                if coin.amount > minimum
                fold total = 0
            {
                total + coin.amount
            };
            let b = for coin in coins,
                amount in amounts
            {
                coin.amount + amount
            };
            let c = for first_coin in first_coins,
                second_coin in second_coins
            {
                first_coin.amount
            };
            let d = for coin in coins
                if coin.amount > minimum
                    && coin.puzzle_hash
                        == expected
            {
                coin
            };
            for coin in function_with_a_long_name(
                    coins,
                    minimum,
                ),
                amount in amounts
                if amount > 0
            {
                assert amount > coin.amount;
            }
        }
    "#]]
    .assert_eq(&output);
    assert_eq!(format_source(&output, &options).unwrap(), output);
}

/// A header fits if it ends within the width with the `{` of its body, and not if the `{` is
/// what goes over it. A header that only has lists then has each of them on a line of its own.
#[test]
fn for_headers_at_the_width() {
    check(
        r"fn main(coins: List<Coin>, amounts: List<Int>, minimum: Int) -> Int {
    for coin in coins if coin.amount > minimum && coin.puzzle_hash == eeeeeeeeeeeeeeeeeeeeeeeeeeee { assert coin.amount > 0; }
    for coin in coins if coin.amount > minimum && coin.puzzle_hash == eeeeeeeeeeeeeeeeeeeeeeeeeeeee { assert coin.amount > 0; }
    for coin in coins, amount in amounts, other_amount in amounts, third in eeeeeeeeeeeeeeeeeeeeee { assert coin.amount > 0; }
    for coin in coins, amount in amounts, other_amount in amounts, third in eeeeeeeeeeeeeeeeeeeeeee { assert coin.amount > 0; }
    0
}
",
        expect![[r#"
            fn main(coins: List<Coin>, amounts: List<Int>, minimum: Int) -> Int {
                for coin in coins if coin.amount > minimum && coin.puzzle_hash == eeeeeeeeeeeeeeeeeeeeeeeeeeee {
                    assert coin.amount > 0;
                }
                for coin in coins
                    if coin.amount > minimum && coin.puzzle_hash == eeeeeeeeeeeeeeeeeeeeeeeeeeeee
                {
                    assert coin.amount > 0;
                }
                for coin in coins, amount in amounts, other_amount in amounts, third in eeeeeeeeeeeeeeeeeeeeee {
                    assert coin.amount > 0;
                }
                for coin in coins,
                    amount in amounts,
                    other_amount in amounts,
                    third in eeeeeeeeeeeeeeeeeeeeeee
                {
                    assert coin.amount > 0;
                }
                0
            }
        "#]],
    );
}

/// A header that fits is followed by its body's `{` after one space, whatever its last part
/// ends with and however the body is laid out.
#[test]
fn for_headers_before_a_block() {
    check(
        r"fn main(coins: List<Coin>, minimum: Int) -> Int {
    for coin in coins if coin.amount > 0 { assert coin.amount > minimum; }
    let a = for coin in coins if coin.amount > 0 && coin.amount < minimum { let doubled = coin.amount * 2; doubled };
    let b = for coin in coins fold total = minimum + 1 { // the total
        total + coin.amount };
    let c = [1, ...for coin in coins if coin.amount > 0 { let doubled = coin.amount * 2; doubled }];
    for coin in coins if coin is Coin | nil { assert coin.amount > minimum; }
    a + b
}
",
        expect![[r#"
            fn main(coins: List<Coin>, minimum: Int) -> Int {
                for coin in coins if coin.amount > 0 {
                    assert coin.amount > minimum;
                }
                let a = for coin in coins if coin.amount > 0 && coin.amount < minimum {
                    let doubled = coin.amount * 2;
                    doubled
                };
                let b = for coin in coins fold total = minimum + 1 {
                    // the total
                    total + coin.amount
                };
                let c = [
                    1,
                    ...for coin in coins if coin.amount > 0 {
                        let doubled = coin.amount * 2;
                        doubled
                    },
                ];
                for coin in coins if coin is Coin | nil {
                    assert coin.amount > minimum;
                }
                a + b
            }
        "#]],
    );
}

/// A body with statements breaks the group around the `for`, as any block with statements does.
#[test]
fn for_bodies_with_statements_break_the_group_around_them() {
    check(
        r"fn main(coins: List<Coin>, amounts: List<Int>) -> Int {
    let argument = length(for coin in coins, amount in amounts { let doubled = amount * 2; doubled });
    let list = [1, ...for coin in coins if coin.amount > 0 { // large
        coin.amount }, 2];
    let sum = 1 + (for coin in coins fold total = 0 { let doubled = coin.amount * 2; total + doubled });
    sum
}
",
        expect![[r#"
            fn main(coins: List<Coin>, amounts: List<Int>) -> Int {
                let argument = length(
                    for coin in coins, amount in amounts {
                        let doubled = amount * 2;
                        doubled
                    },
                );
                let list = [
                    1,
                    ...for coin in coins if coin.amount > 0 {
                        // large
                        coin.amount
                    },
                    2,
                ];
                let sum = 1
                    + (
                        for coin in coins fold total = 0 {
                            let doubled = coin.amount * 2;
                            total + doubled
                        }
                    );
                sum
            }
        "#]],
    );
}

/// A block after a condition that ends in a union of types is separated from it once.
#[test]
fn blocks_after_a_union_in_a_condition() {
    check(
        r"fn main(x: Bool, y: Any) -> Int {
    if x && y is A | B { return 1; }
    if some_condition_with_a_long_name && another_condition_with_a_long_name && y is SomeTypeWithALongName | AnotherType { return 2; }
    match x && y is A | B { true => 1, false => 0 }
}
",
        expect![[r#"
            fn main(x: Bool, y: Any) -> Int {
                if x && y is A | B {
                    return 1;
                }
                if some_condition_with_a_long_name
                    && another_condition_with_a_long_name
                    && y is SomeTypeWithALongName | AnotherType
                {
                    return 2;
                }
                match x && y is A | B {
                    true => 1,
                    false => 0,
                }
            }
        "#]],
    );
}

/// Comments that end their line, or start one, in every place of a header that they break.
#[test]
fn for_header_comments_that_break_it() {
    check(
        r"fn main(coins: List<Coin>, minimum: Int) -> Int {
    let a = for coin in coins /* over
    two lines */ if coin.amount > minimum fold total = 0 { total + coin.amount };
    let b = for coin in coins if coin.amount > minimum /* over
    two lines */ { coin.amount };
    let c = for coin in coins
    /* starts a line */ if coin.amount > minimum { coin.amount };
    let d = for coin in coins if coin.amount > minimum
    /* starts a line */ { coin.amount };
    let e = for // after the keyword
    coin in coins if coin.amount > minimum { coin.amount };
    let f = for
    // on a line of its own
    coin in coins if coin.amount > minimum { coin.amount };
    a + b
}
",
        expect![[r#"
            fn main(coins: List<Coin>, minimum: Int) -> Int {
                let a = for coin in coins /* over
                two lines */
                    if coin.amount > minimum
                    fold total = 0
                {
                    total + coin.amount
                };
                let b = for coin in coins
                    if coin.amount > minimum /* over
                two lines */
                {
                    coin.amount
                };
                let c = for coin in coins
                    /* starts a line */
                    if coin.amount > minimum
                {
                    coin.amount
                };
                let d = for coin in coins
                    if coin.amount > minimum
                    /* starts a line */
                {
                    coin.amount
                };
                let e = for // after the keyword
                    coin in coins
                    if coin.amount > minimum
                {
                    coin.amount
                };
                let f = for
                    // on a line of its own
                    coin in coins
                    if coin.amount > minimum
                {
                    coin.amount
                };
                a + b
            }
        "#]],
    );
}

/// Blank lines before the comments in a header, and between them, aren't kept either.
#[test]
fn for_header_comments_after_blank_lines() {
    check(
        "fn main() { let a = for\n\n// item\n\nx in xs\n\n// filter\n\n// more\n\nif x > 0\n\n// body\n\n{ x }; }",
        expect![[r#"
            fn main() {
                let a = for
                    // item
                    x in xs
                    // filter
                    // more
                    if x > 0
                    // body
                {
                    x
                };
            }
        "#]],
    );
}

/// Line breaks and blank lines after the `for` and between the parts of a header don't change
/// how it's formatted, with or without a comment that doesn't end its line.
#[test]
fn for_header_line_breaks_are_not_kept() {
    let source = "fn main() { let a = for /* a */\n\nx in xs, /* b */\n\ny in ys /* c */\n\nif x > 0 /* d */\nfold sum = 0 /* e */\n\n{ sum }; }";

    check(
        source,
        expect![[r#"
        fn main() {
            let a = for /* a */ x in xs, /* b */ y in ys /* c */ if x > 0 /* d */ fold sum = 0 /* e */ {
                sum
            };
        }
    "#]],
    );
    assert_eq!(
        format_source(source, &FormatOptions::default()).unwrap(),
        format_source(&source.replace('\n', " "), &FormatOptions::default()).unwrap()
    );
}

#[test]
fn match_arm_bindings() {
    check(
        "fn main(x: A | (Int, Int) | List<Int>) -> Int {\n    match x { A{a,b:c,...rest,}=>a+c, (Int,Int)as(first,rest,) => { first }, nil   as   empty => 0,\n (Int, List<Int>)  as  [ first , ...rest ]=>first, A as{a}=>a }\n}\n",
        expect![[r#"
            fn main(x: A | (Int, Int) | List<Int>) -> Int {
                match x {
                    A { a, b: c, ...rest } => a + c,
                    (Int, Int) as (first, rest) => { first }
                    nil as empty => 0,
                    (Int, List<Int>) as [first, ...rest] => first,
                    A as { a } => a,
                }
            }
        "#]],
    );
}

#[test]
fn match_arm_binding_comments() {
    check(
        "fn main(x: A | nil) -> Int {\n    match x {\n        A /* type */ { a, /* field */ b } /* binding */ => a + b, // arm\n        // own line\n        nil /* before */ as /* after */ none => 0,\n    }\n}\n",
        expect![[r#"
            fn main(x: A | nil) -> Int {
                match x {
                    A /* type */ { a, /* field */ b } /* binding */ => a + b, // arm
                    // own line
                    nil /* before */ as /* after */ none => 0,
                }
            }
        "#]],
    );
}

#[test]
fn long_match_arm_bindings_are_wrapped() {
    check(
        "fn main(x: Shape) -> Int {\n    inline match x { Shape::Rectangle { width_of_the_rectangle, height_of_the_rectangle, depth_of_the_rectangle: renamed_depth } => width_of_the_rectangle, _ => 0 }\n}\n",
        expect![[r#"
            fn main(x: Shape) -> Int {
                inline match x {
                    Shape::Rectangle {
                        width_of_the_rectangle,
                        height_of_the_rectangle,
                        depth_of_the_rectangle: renamed_depth,
                    } => width_of_the_rectangle,
                    _ => 0,
                }
            }
        "#]],
    );
}

#[test]
fn match_arm_conditions() {
    check(
        "fn main(x: A | (Int, Int) | Int) -> Int {\n    match x { A{a}if   a>1=>a, A  if(x.a<0) => { 1 }, (Int,Int)as(first,rest)if first>rest&&rest>0=>if first > 1 { 1 } else { 2 }, Int   if  x  is  0=>match x { _ => 2 } _ if!true => 3,\n _=>4 }\n}\n",
        expect![[r#"
            fn main(x: A | (Int, Int) | Int) -> Int {
                match x {
                    A { a } if a > 1 => a,
                    A if (x.a < 0) => { 1 }
                    (Int, Int) as (first, rest) if first > rest && rest > 0 => if first > 1 {
                        1
                    } else {
                        2
                    }
                    Int if x is 0 => match x {
                        _ => 2,
                    }
                    _ if !true => 3,
                    _ => 4,
                }
            }
        "#]],
    );
}

#[test]
fn match_arm_condition_comments() {
    check(
        "fn main(x: A | nil) -> Int {\n    match x {\n        A { a } /* binding */ if /* keyword */ a > 1 /* condition */ => a, // arm\n        // own line\n        A if x.a > 0 // trailing\n            => 1,\n        _ => 0,\n    }\n}\n",
        expect![[r#"
            fn main(x: A | nil) -> Int {
                match x {
                    A { a } /* binding */ if /* keyword */ a > 1 /* condition */ => a, // arm
                    // own line
                    A if x.a > 0 // trailing
                    => 1,
                    _ => 0,
                }
            }
        "#]],
    );
}

#[test]
fn long_match_arm_conditions_are_wrapped() {
    check(
        "fn main(x: Shape) -> Int {\n    match x { Shape::Rectangle { width_of_the_rectangle, height_of_the_rectangle } if width_of_the_rectangle > height_of_the_rectangle && height_of_the_rectangle > 1000000 => width_of_the_rectangle, Shape::Circle { radius } if is_a_very_large_radius_for_a_circle(radius, 100000000000000000000000000000) => 1, _ => 0 }\n}\n",
        expect![[r#"
            fn main(x: Shape) -> Int {
                match x {
                    Shape::Rectangle {
                        width_of_the_rectangle,
                        height_of_the_rectangle,
                    } if width_of_the_rectangle > height_of_the_rectangle
                        && height_of_the_rectangle > 1000000 => width_of_the_rectangle,
                    Shape::Circle { radius } if is_a_very_large_radius_for_a_circle(
                        radius,
                        100000000000000000000000000000,
                    ) => 1,
                    _ => 0,
                }
            }
        "#]],
    );
}

#[test]
fn match_statement_arm_bindings() {
    check(
        "fn main(x: A | nil) -> Int {\n    match x { A { a } => { return a; }, nil => {} }\n    match x { A { a } => if a > 1 { 1 } else { 2 }, nil => 0 }\n}\n",
        expect![[r#"
            fn main(x: A | nil) -> Int {
                match x {
                    A { a } => {
                        return a;
                    }
                    nil => {}
                }
                match x {
                    A { a } => if a > 1 {
                        1
                    } else {
                        2
                    }
                    nil => 0,
                }
            }
        "#]],
    );
}

#[test]
fn struct_initializer_spread() {
    check(
        "fn main(){let a=Point{...point,x:1};let b=Point{... point . inner ,};let c=Point{...make_a_point_with_a_long_name(first_argument,second_argument),x:first_argument+second_argument,y};let d=Point{// before\n...point,// after\nx:1};}",
        expect![[r#"
            fn main() {
                let a = Point { ...point, x: 1 };
                let b = Point { ...point.inner };
                let c = Point {
                    ...make_a_point_with_a_long_name(first_argument, second_argument),
                    x: first_argument + second_argument,
                    y,
                };
                let d = Point {
                    // before
                    ...point, // after
                    x: 1,
                };
            }
        "#]],
    );
}

#[test]
fn malformed_output_is_an_internal_error() {
    let text = "fn incomplete(";
    let FormatError::Internal(message) = super::parse_output(text).unwrap_err() else {
        panic!("malformed output must not be reported as a source error");
    };
    assert!(message.contains("formatted source contains syntax errors"));
    assert!(!message.contains(text));
}
