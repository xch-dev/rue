use super::*;
use crate::{parse, verify_equivalence};

#[test]
fn comments_are_preserved_once() {
    check(
        "// lead\nfn main(/* a */x:Int){// before\nlet y=x/* op */+1; // trailing\n// tail\ny}",
        expect![[r#"
            // lead
            fn main(/* a */ x: Int) {
                // before
                let y = x /* op */ + 1; // trailing
                // tail
                y
            }
        "#]],
    );
}

#[test]
fn comment_position_matrix() {
    check(
        "/* file */\nfn main(/* parameter */x:Int)->Int{let y=[/* dangling */];x/* left */+/* right */1}// eof",
        expect![[r#"
            /* file */
            fn main(/* parameter */ x: Int) -> Int {
                let y = [ /* dangling */ ];
                x /* left */ + /* right */ 1
            } // eof
        "#]],
    );
}

#[test]
fn multiline_comment_text_is_exact() {
    let output = format_source(
        "fn main(){/* first  \nsecond */1}",
        &FormatOptions::default(),
    )
    .unwrap();
    assert!(output.contains("/* first  \nsecond */"));
}

#[test]
fn comment_and_blank_line_boundaries() {
    check(
        "//! file\n\n/* before */const VALUE:Int=1;/* between */\n\nfn main(){let list=[/* open */1,/* item */2/* close */];let value=1/* before op */+/* after op */2;// trailing\n/* own line */\nvalue}// eof",
        expect![[r#"
            //! file

            /* before */ const VALUE: Int = 1; /* between */

            fn main() {
                let list = [/* open */ 1, /* item */ 2 /* close */ ];
                let value = 1 /* before op */ + /* after op */ 2; // trailing
                /* own line */
                value
            } // eof
        "#]],
    );
}

#[test]
fn separated_file_banner_stays_detached_from_first_item() {
    check(
        "// This puzzle has not been audited.\n\n// Item documentation.\nstruct Example{value:Int}",
        expect![[r#"
            // This puzzle has not been audited.

            // Item documentation.
            struct Example {
                value: Int,
            }
        "#]],
    );
}

#[test]
fn comments_inside_broken_delimiters() {
    let options = FormatOptions {
        max_width: 32,
        ..FormatOptions::default()
    };
    let output = format_source(
        "fn comments(){consume(first_argument,// first\nsecond_argument,/* third */third_argument);[first_argument,// spread\n...remaining_arguments]}",
        &options,
    )
    .unwrap();
    expect![[r#"
        fn comments() {
            consume(
                first_argument, // first
                second_argument, /* third */ third_argument,
            );
            [
                first_argument, // spread
                ...remaining_arguments,
            ]
        }
    "#]]
    .assert_eq(&output);
    assert_eq!(format_source(&output, &options).unwrap(), output);
}

#[test]
fn comments_between_if_else_branches_stay_attached() {
    check(
        "fn choose(value:Int)->Int{if value>0{// positive\n1}else if value<0{/* negative */-1}else{// zero\n0}}",
        expect![[r#"
            fn choose(value: Int) -> Int {
                if value > 0 {
                    // positive
                    1
                } else if value < 0 {
                    /* negative */ -1
                } else {
                    // zero
                    0
                }
            }
        "#]],
    );
}

#[test]
fn excessive_blank_lines_are_normalized_around_comments() {
    check(
        "const FIRST:Int=1;\n\n\n// second group\n\n\nconst SECOND:Int=2;\n\n\n\nfn main(){FIRST+SECOND}",
        expect![[r#"
            const FIRST: Int = 1;

            // second group

            const SECOND: Int = 2;

            fn main() {
                FIRST + SECOND
            }
        "#]],
    );
}

#[test]
fn comment_only_files_and_comments_at_physical_eof() {
    check(
        "// only",
        expect![[r#"
        // only
    "#]],
    );
    check(
        "/* only */",
        expect![[r#"
        /* only */
    "#]],
    );
    check(
        "fn main() {} // eof",
        expect![[r#"
        fn main() {} // eof
    "#]],
    );
}

#[test]
fn comment_line_endings_are_normalized() {
    check(
        "// header\r\n\r\nfn main(){// body\r\n1}\r\n",
        expect![[r#"
            // header

            fn main() {
                // body
                1
            }
        "#]],
    );
}

#[test]
fn trailing_comments_do_not_absorb_item_boundaries() {
    check(
        "const FIRST:Int=1; // first\n\nconst SECOND:Int=2; /* second */\n\nfn main(){FIRST+SECOND}",
        expect![[r#"
            const FIRST: Int = 1; // first

            const SECOND: Int = 2; /* second */

            fn main() {
                FIRST + SECOND
            }
        "#]],
    );
}

#[test]
fn comments_between_postfix_operations_keep_their_position() {
    check(
        "fn main(){value/* call */(/* arg */1)/* field */.field/* cast */as Int}",
        expect![[r#"
            fn main() {
                value /* call */ (/* arg */ 1) /* field */ .field /* cast */ as Int
            }
        "#]],
    );
}

#[test]
fn comments_inside_empty_delimiters_are_preserved() {
    check(
        "fn main(){consume(/* no arguments */);[/* no items */]}",
        expect![[r#"
            fn main() {
                consume( /* no arguments */ );
                [ /* no items */ ]
            }
        "#]],
    );
}

#[test]
fn multiline_comments_force_stable_expression_boundaries() {
    check(
        "fn main(){let value=1;/* first\nsecond */value/* third\nfourth */+1}",
        expect![[r#"
            fn main() {
                let value = 1; /* first
            second */
                value /* third
            fourth */
                    + 1
            }
        "#]],
    );
}

#[test]
fn comments_between_conditional_branches_are_not_duplicated() {
    check(
        "fn main(value:Int){if value>0{1}/* between */else if value<0{2}/* final */else{3}}",
        expect![[r#"
            fn main(value: Int) {
                if value > 0 {
                    1
                } /* between */ else if value < 0 {
                    2
                } /* final */ else {
                    3
                }
            }
        "#]],
    );
}

#[test]
fn comments_before_closing_delimiters_are_indented() {
    check(
        "struct S{a:Int,\n// field\n}\nfn main(a:Int,\n// parameter\n// second\n)->List<Int>{let s=S{a:1,\n// value\n};let x=f(1,\n// argument\n);[a,x,\n// item\n]}",
        expect![[r#"
            struct S {
                a: Int,
                // field
            }

            fn main(
                a: Int,
                // parameter
                // second
            ) -> List<Int> {
                let s = S {
                    a: 1,
                    // value
                };
                let x = f(
                    1,
                    // argument
                );
                [
                    a,
                    x,
                    // item
                ]
            }
        "#]],
    );
}

#[test]
fn block_comments_after_items_have_no_trailing_space() {
    check(
        "fn g() {} /* c */ import x::y;\nconst A: Int = 1; /* d */",
        expect![[r#"
            import x::y;

            fn g() {} /* c */

            const A: Int = 1; /* d */
        "#]],
    );
}

#[test]
fn block_comments_after_inner_attributes_have_no_trailing_space() {
    check(
        "#![allow(a)] /* c */ import x::y;",
        expect![[r#"
        #![allow(a)] /* c */

        import x::y;
    "#]],
    );
}

#[test]
fn closing_braces_go_on_their_own_line_after_block_comments() {
    check(
        "mod m { fn f() {} /* c */ }\nmod n { #![allow(a)] /* c */ }\nfn f() -> Int { 1 /* c */ }\nfn g() -> Int {\n    let x = 1; /* c */ }",
        expect![[r#"
            mod m {
                fn f() {} /* c */
            }

            mod n {
                #![allow(a)] /* c */
            }

            fn f() -> Int {
                1 /* c */
            }

            fn g() -> Int {
                let x = 1; /* c */
            }
        "#]],
    );
}

#[test]
fn closing_braces_of_wrapped_groups_go_on_their_own_line_after_block_comments() {
    check(
        "fn main() -> S {\n    S { a: 1111111111111111111111111111111111111111111111, b: 222222222222222222222222222222222 /* c */ }\n}\nfn h() -> S { S { a: 1, b: 2 /* c */ } }",
        expect![[r#"
            fn main() -> S {
                S {
                    a: 1111111111111111111111111111111111111111111111,
                    b: 222222222222222222222222222222222, /* c */
                }
            }

            fn h() -> S {
                S { a: 1, b: 2 /* c */ }
            }
        "#]],
    );
}

#[test]
fn consecutive_block_comments_are_separated_by_one_space() {
    check(
        "fn f() {} /* a */ /* b */\nfn main() -> Int {\n    let x = 1; /* a */ /* b */\n    f(/* a */ /* b */ 1)\n}",
        expect![[r#"
            fn f() {} /* a */ /* b */

            fn main() -> Int {
                let x = 1; /* a */ /* b */
                f(/* a */ /* b */ 1)
            }
        "#]],
    );
}

#[test]
fn comments_before_items_go_after_the_blank_line() {
    check(
        "fn f() {}\n// doc\nfn g() {}\nconst A: Int = 1;\n// doc\nconst B: Int = 2;\nimport x::y;\n// doc\nimport x::z;\nmod m {\n    #![allow(a)]\n    // doc\n    fn f() {}\n}",
        expect![[r#"
            import x::y;
            // doc
            import x::z;

            fn f() {}

            // doc
            fn g() {}

            const A: Int = 1;
            // doc
            const B: Int = 2;

            mod m {
                #![allow(a)]

                // doc
                fn f() {}
            }
        "#]],
    );
}

#[test]
fn comments_followed_by_a_blank_line_stay_after_the_previous_item() {
    check(
        "struct A {}\n// Section\n\nstruct B {}",
        expect![[r#"
            struct A {}
            // Section

            struct B {}
        "#]],
    );
}

#[test]
fn comments_after_a_trailing_comment_keep_one_blank_line_before_them() {
    // Found by the property tests: a second format added another blank line before `// doc`
    check(
        "fn f() {} // trailing\n// doc\nfn g() {}\nfn h() {} /* trailing */\n\n/* doc */\nfn i() {}\nconst A: Int = 1; // trailing\n\n// doc\nconst B: Int = 2;",
        expect![[r#"
            fn f() {} // trailing

            // doc
            fn g() {}

            fn h() {} /* trailing */

            /* doc */
            fn i() {}

            const A: Int = 1; // trailing

            // doc
            const B: Int = 2;
        "#]],
    );
}

#[test]
fn multiline_comments_after_a_trailing_comment_keep_one_blank_line_before_them() {
    // Found by the property tests: the multiline comment added a line break of its own after the
    // one ending the trailing comment, so each format added another blank line before it
    check(
        "fn f() {} /* trailing */\n/* multi\nline */\nfn g() {}\nfn h() {} /* trailing */\n/* multi\nline */\n\nfn i() {} /* trailing */\n/* multi\nline */",
        expect![[r#"
            fn f() {} /* trailing */

            /* multi
            line */
            fn g() {}

            fn h() {} /* trailing */

            /* multi
            line */

            fn i() {} /* trailing */
            /* multi
            line */
        "#]],
    );
}

#[test]
fn block_comments_at_the_end_of_the_file_have_no_trailing_space() {
    // Found in review: sorting moved `/* x */` to the end of the file, and the space after it was
    // only removed at the end of a line, not at the end of the file
    check(
        "import c; /* x */ import b;",
        expect![[r#"
            import b;
            import c; /* x */
        "#]],
    );
}

#[test]
fn multiline_comments_at_the_start_of_a_line_add_no_blank_lines() {
    // The same fix stops a multiline comment from adding a blank line at the start of the file,
    // after a file header, and after an import group's opening comment
    check(
        "/* multi\nline */\nfn f() {}",
        expect![[r#"
            /* multi
            line */
            fn f() {}
        "#]],
    );
    check(
        "// header\n\n/* multi\nline */\nfn f() {}",
        expect![[r#"
            // header

            /* multi
            line */
            fn f() {}
        "#]],
    );
    check(
        "import a::{ /* trailing */\n/* multi\nline */\nb};",
        expect![[r#"
            import a::{ /* trailing */
                /* multi
            line */
                b,
            };
        "#]],
    );
}

#[test]
fn doc_comments_stay_next_to_their_declarations() {
    // A blank line between a `///` comment and its declaration would stop it documenting it, so
    // none is added there, even between attributes or in a struct's fields
    check(
        "/// The first.\nfn first()->Int{1}\n/// Above.\n#[allow(unused_function)]\n/// After.\nfn second()->Int{2}\n/// A point.\nstruct Point{\n/// Across.\nx:Int,y:Int,\n/// Up.\nz:Int}\n/// A direction.\nenum Direction{\n/// Up.\nUp,Down}",
        expect![[r#"
            /// The first.
            fn first() -> Int {
                1
            }

            /// Above.
            #[allow(unused_function)]
            /// After.
            fn second() -> Int {
                2
            }

            /// A point.
            struct Point {
                /// Across.
                x: Int,
                y: Int,
                /// Up.
                z: Int,
            }

            /// A direction.
            enum Direction {
                /// Up.
                Up,
                Down,
            }
        "#]],
    );
}

/// The check of the output, which the formatter never fails itself.
#[test]
fn comments_around_a_removed_comma_cannot_change() {
    let unchanged = |after: &str| {
        let source = |list: &str| format!("fn main() -> Int {{\n    f(1, 2{list})\n}}\n");
        let before = parse(&source(" /* a */, /* b */")).unwrap();
        verify_equivalence(&before, &parse(&source(after)).unwrap()).is_ok()
    };

    assert!(unchanged(" /* a */ /* b */ "));
    assert!(unchanged(" /* a */, /* b */"));
    assert!(!unchanged(" /* b */ /* a */ "));
    assert!(!unchanged(" /* a */ "));
    assert!(!unchanged(" /* a */ /* a */ /* b */ "));
}
