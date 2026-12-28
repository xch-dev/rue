# Lints

Every lint, with its stable name (use it in `Rue.toml` or `#![warn(...)]` attributes), its
default level, and what it reports. `rue lints` prints the same tables in the terminal.

Size note: this file is a reference table. Search it by heading or lint name instead of
reading it whole.

| Lint | Default | Description |
| --- | --- | --- |
| `unused_function` | warn | Functions that are never used |
| `unused_constant` | warn | Constants that are never used |
| `unused_binding` | warn | Let bindings that are never used |
| `unused_parameter` | warn | Function parameters that are never used |
| `unused_struct` | warn | Structs that are never used |
| `unused_type_alias` | warn | Type aliases that are never used |
| `unused_enum` | warn | Enums that are never used |
| `unused_generic_type` | warn | Generic type parameters that are never used |
| `unused_import` | warn | Imports that are never used |
| `unused_value` | warn | Values returned by expression statements that are discarded |
| `unused_struct_field` | warn | Struct fields that are never read, in structs whose values are only ever read by field |
| `unused_struct_spread` | warn | Struct initializers that spread a value (`...value`) but specify every field that isn't a constant, so nothing is read from it |
| `unused_export` | warn | Exported items of a module that are only used inside of it |
| `empty_generics` | warn | Empty generic parameter or argument lists |
| `unnecessary_cast` | warn | Casts between types that are already compatible |
| `unnecessary_guard` | warn | Type guards between types that are already compatible |
| `indistinguishable_guard` | warn | Type guards that are always true at runtime |
| `unnecessary_plus` | warn | Unary `+` operators, which have no effect |
| `unnecessary_return` | warn | `return` statements directly in a function body, which can end in an expression instead |
| `constant_condition` | warn | Conditions that always evaluate to the same value |
| `double_negation` | warn | Use of `--`, which could be confused with a decrement operator |
| `unreachable_code` | warn | Code after a `return`, `raise` or other expression that never finishes, which is never evaluated |
| `inline_if_may_raise` | warn | `inline if` branches that can raise, even though both are always evaluated |
| `inline_match_may_raise` | warn | `inline match` arms that can raise, even though every arm is always evaluated |
| `bool_operator_may_raise` | warn | `&` and `\|` on `Bool` whose right operand can raise, even though it's evaluated when the left operand already decides the result |
| `inline_value_may_fail` | warn | `inline` bindings, constants and `inline fn` arguments that can fail, but aren't always evaluated, so their check can be skipped |
| `self_comparison` | warn | Comparisons and operations between an expression and itself, which always have the same result |
| `identical_branches` | warn | `if` expressions whose branches are the same, so the condition has no effect |
| `duplicate_condition` | warn | Conditions in an `else if` chain, `&&` or `\|\|` that repeat an earlier one |
| `unreachable_match_arm` | warn | `match` arms that are never taken, since the arms before them handle every value they match |
| `indistinguishable_match_arm` | warn | `match` arms that also handle other members of a union, since they can't be told apart from them at runtime |
| `redundant_union_member` | warn | Members of written union types whose values are all values of another member, so the union is the same without them |
| `indistinguishable_union_member` | warn | Members of written union types whose values are all valid values of another member at runtime, such as `nil` in `Int \| nil`, so a type guard or `match` can't tell them apart |
| `imprecise_narrowing` | warn | Type guards and `match` arms that leave too many combinations of a struct's fields to narrow it by, so the fields that are left are merged and the struct is wider than it could be |
| `bool_comparison` | warn | Comparisons with `true` or `false`, which can use the value or its negation instead |
| `needless_bool` | warn | `if` expressions that return `true` and `false`, which can use the condition instead |
| `negated_condition` | allow | `if` expressions with a negated condition and an `else` branch, which can swap the branches instead |
| `collapsible_if` | warn | `else` blocks that only contain an `if` expression, which can be written as `else if` |
| `manual_assert` | warn | `if` statements that only `raise`, which can be written as an `assert` |
| `needless_let_return` | warn | Blocks that end by returning a binding declared directly before, which can end in its value instead |
| `redundant_field_names` | warn | Struct fields written as `name: name`, which can use the shorthand `name` instead |
| `redundant_match_arm_as` | warn | Struct bindings of match arms written after `as`, which they don't need |
| `unnecessary_parens` | warn | Parentheses that don't change how an expression is evaluated |
| `naming_convention` | warn | Names that don't follow the naming convention for what they name |
| `shadowed_binding` | allow | Bindings and parameters that shadow another binding or parameter with the same name |
| `prelude_over_enclosing_item` | warn | Names in inline modules that refer to the prelude or a builtin, while an enclosing module has an item with the same name, which inline modules don't see |
| `debug_statement` | allow | `debug` statements, which shouldn't be left in a release build |
| `missing_docs` | allow | Exported items, and the fields and variants of exported structs and enums, that have no documentation (`///` comments) |
| `unconditional_recursion` | warn | Functions that call themselves on every path, so they never return |
| `needless_keccak256_verify` | allow | `keccak256_verify` calls, which can be written as `assert keccak256(value) == hash` after hard fork 2 (warns by default with `hard_fork_2`) |
| `manual_sha256tree` | allow | Tree hashes computed with `tree_hash`, `tree_hash_atom` or `tree_hash_pair` from the standard library, which the cheaper `sha256tree` operator computes after hard fork 2 (warns by default with `hard_fork_2`) |
| `bracketed_for` | warn | Lists whose only item is a `for` expression, which is a list already, so the brackets make a list with one list in it |
| `bytes_int_confusion` | warn | Casts of byte literals to `Int` whose value is negative or not in canonical form |
| `unknown_lint` | warn | Lint names in attributes or `Rue.toml` that don't refer to a known lint or group |
| `unfulfilled_lint_expectation` | warn | `expect` attributes whose lint is never reported inside of them |
| `unchecked_shape` | warn | Solution values compared against nil where only the comparison's truthiness is observed, without a shape guard, so a malformed value is treated as non-nil instead of failing the spend |
| `malleable_condition` | warn | Solution data that flows into an output condition that no trusted signature covers and no assertion pins to the coin, so a relayer can change it and the spend still succeeds |
| `passthrough_conditions` | warn | Conditions from the solution or an inner puzzle that are output as they are, so whoever provides the solution, or the inner puzzle, can output any condition, including ones the puzzle is meant to control |
| `unbound_announcement` | warn | Announcements and concurrent spends asserted without binding them to a coin id or puzzle hash that whoever provides the solution can't choose, so an announcement they make themselves, or one made for another spend, satisfies the assertion |
| `unchecked_recreate` | warn | Coins that are recreated with an amount that isn't fixed by the puzzle, without an `AssertMyAmount` or an `AssertMyCoinId` built with `coinid` on every path that recreates them, so the new coin's amount isn't tied to the amount that the coin holds and whoever provides the solution can claim any amount |
| `singleton_parity` | warn | Coins that continue a lineage with the odd output of an inner puzzle, as a singleton does, where nothing limits them to one in a spend, or where the coin's own amount isn't asserted and required to be odd, so two coins can claim the same lineage |
| `unsigned_fee` | warn | Signatures that don't cover the amount that the coin holds (`AggSigParent`, `AggSigPuzzle`, `AggSigParentPuzzle`, `AggSigUnsafe`), output with nothing else that says it, so the fee isn't part of what's signed: the same signature spends another coin that holds more, and the difference is a fee that whoever relays the spend can take |

## Groups

| Group | Description | Lints |
| --- | --- | --- |
| `unused` | Code that is never used | `unused_function`, `unused_constant`, `unused_binding`, `unused_parameter`, `unused_struct`, `unused_type_alias`, `unused_enum`, `unused_generic_type`, `unused_import`, `unused_value`, `unused_struct_field`, `unused_struct_spread`, `unused_export` |
| `style` | Code that works, but could be written more simply or idiomatically | `empty_generics`, `unnecessary_cast`, `unnecessary_guard`, `redundant_union_member`, `unnecessary_plus`, `unnecessary_return`, `bool_comparison`, `needless_bool`, `negated_condition`, `collapsible_if`, `manual_assert`, `needless_let_return`, `redundant_field_names`, `redundant_match_arm_as`, `unnecessary_parens`, `naming_convention`, `shadowed_binding` |
| `suspicious` | Code that's likely to be a mistake | `indistinguishable_guard`, `constant_condition`, `double_negation`, `unreachable_code`, `inline_if_may_raise`, `inline_match_may_raise`, `bool_operator_may_raise`, `inline_value_may_fail`, `self_comparison`, `identical_branches`, `duplicate_condition`, `unreachable_match_arm`, `indistinguishable_match_arm`, `indistinguishable_union_member`, `unconditional_recursion`, `bytes_int_confusion`, `bracketed_for`, `prelude_over_enclosing_item` |
| `security` | Conditions that whoever provides the solution, or an inner puzzle, can choose | `unchecked_shape`, `malleable_condition`, `passthrough_conditions`, `unbound_announcement`, `unchecked_recreate`, `singleton_parity`, `unsigned_fee` |

## Common lints, with examples

Each example is a complete program: the bad one triggers the lint, the fixed one doesn't.

| Lint | Bad | Fixed |
| --- | --- | --- |
| `unused_function` | `fn helper() -> Int {     1 }  fn main() -> Int {     0 }` | `fn main() -> Int {     0 }` |
| `unused_binding` | `fn main() -> Int {     let x = 1;     0 }` | `fn main() -> Int {     let _x = 1;     0 }` |
| `unused_import` | `import std::list::length;  fn main() -> Int {     0 }` | `fn main() -> Int {     0 }` |
| `unnecessary_cast` | `fn f(a: Int) -> Int {     a as Int }  fn main() -> Int {     f(1) }` | `fn f(a: Int) -> Int {     a }  fn main() -> Int {     f(1) }` |
| `unnecessary_return` | `fn f() -> Int {     return 1; }  fn main() -> Int {     f() }` | `fn f() -> Int {     1 }  fn main() -> Int {     f() }` |
| `constant_condition` | `fn main() -> Int {     if true { 1 } else { 2 } }` | `fn main() -> Int {     1 }` |
| `unreachable_code` | `fn f() -> Int {     return 1;     2 }  fn main() -> Int {     f() }` | `fn f() -> Int {     1 }  fn main() -> Int {     f() }` |
| `identical_branches` | `fn f(x: Int) -> Int {     if x == 0 { 1 } else { 1 } }  fn main() -> Int {     f(0) }` | `fn f(_x: Int) -> Int {     1 }  fn main() -> Int {     f(1) }` |
| `bool_comparison` | `fn f(x: Bool) -> Int {     if x == true { 1 } else { 2 } }  fn main() -> Int {     f(true) }` | `fn f(x: Bool) -> Int {     if x { 1 } else { 2 } }  fn main() -> Int {     f(true) }` |
| `needless_bool` | `fn f(x: Bool) -> Bool {     if x { true } else { false } }  fn main() -> Bool {     f(true) }` | `fn f(x: Bool) -> Bool {     x }  fn main() -> Bool {     f(true) }` |
| `collapsible_if` | `fn f(a: Bool, b: Bool) -> Int {     if a { 1 } else { if b { 2 } else { 3 } } }  fn main() -> Int {     f(true, false) }` | `fn f(a: Bool, b: Bool) -> Int {     if a { 1 } else if b { 2 } else { 3 } }  fn main() -> Int {     f(true, false) }` |
| `manual_assert` | `fn f(x: Int) -> Int {     if x == 0 { raise "x" }     x }  fn main() -> Int {     f(1) }` | `fn f(x: Int) -> Int {     assert x != 0;     x }  fn main() -> Int {     f(1) }` |
| `needless_let_return` | `fn f() -> Int {     let x = 1;     x }  fn main() -> Int {     f() }` | `fn f() -> Int {     1 }  fn main() -> Int {     f() }` |
| `redundant_field_names` | `struct Point {     x: Int,     y: Int, }  fn main() -> Int {     let x = 1;     let y = 2;     Point { x: x, y: y }.x }` | `struct Point {     x: Int,     y: Int, }  fn main() -> Int {     let x = 1;     let y = 2;     Point { x, y }.x }` |
| `unnecessary_parens` | `fn main() -> Int {     let x = (1 + 2);     x }` | `fn main() -> Int {     let x = 1 + 2;     x }` |
