# Errors

Every error `rue build` and `rue test` can report, with its stable code. Search this
file by the words in the message you saw. The `candidates` in a diagnostic's note or
JSON `candidates` array list the names that were meant, so you copy one instead of guessing.
`rue explain <code>` prints the same row for one code. Lint diagnostics use the lint's
name as their code; see [lints.md](lints.md).

Size note: this file is a reference table. Search it by heading or message word instead of
reading it whole.

| Code | Seen (message) | Cause | Write |
| --- | --- | --- | --- |
| E0001 | Unknown `…` | A character the lexer doesn't know | Remove it, or check for a stray unicode character |
| E0002 | Attributes can only be used on items and statements | — | — |
| E0003 | Inner attributes can only be used at the start of a file or module | — | — |
| E0004 | Unknown attribute `…` | — | — |
| E0005 | Attribute `…` expects a list of lint names | — | — |
| E0006 | Cannot set lint `…` to `…`, since it's forbidden by … | — | — |
| E0007 | Cannot set lint group `…` to `…`, since `…` is forbidden by … | — | — |
| E0008 | Expected …, found … | Syntax that doesn't fit here | The message lists what was expected; fix the syntax by hand (`rue fmt` skips files with syntax errors) |
| E0009 | Struct initializer needs parentheses here, since a `{` after `…` would start a block | — | — |
| E0010 | Unterminated block comment | — | — |
| E0011 | Unterminated string literal | A string literal that never ends | Close it with a quote |
| E0012 | Unterminated hex literal | A hex literal `0x` with no digits after it | Write at least one hex digit after `0x`, e.g. `0xab` |
| E0013 | Unterminated binary literal | A binary literal `0b` with no digits after it | Write at least one binary digit after `0b`, e.g. `0b101` |
| E0014 | Unterminated octal literal | An octal literal `0o` with no digits after it | Write at least one octal digit after `0o`, e.g. `0o17` |
| E0015 | Unknown character escape `…` | — | — |
| E0016 | Invalid hex escape, which must be `\x` followed by two hex digits | — | — |
| E0017 | Hex escape is out of range, since only ASCII characters up to `\x7f` can be escaped | — | — |
| E0018 | Invalid unicode escape, which must be `\u{...}` with 1 to 6 hex digits | — | — |
| E0019 | Invalid unicode escape, since it isn't a code point up to `\u{10ffff}` or is a surrogate | — | — |
| E0020 | Nested too deeply, since the limit is … levels | — | — |
| E0021 | Missing function body | — | — |
| E0022 | External function paths must be relative | — | — |
| E0023 | External function path must have a `.hex` extension | — | — |
| E0024 | External functions cannot be loaded from this source | — | — |
| E0025 | Failed to read external function: … | — | — |
| E0026 | External function contains invalid hex: … | — | — |
| E0027 | External function contains invalid CLVM: … | — | — |
| E0028 | Duplicate symbol `…` found in scope | Two items with the same name in one scope | Rename one of them |
| E0029 | Duplicate type `…` found in scope | Two items with the same name in one scope | Rename one of them |
| E0030 | Type `…` refers to itself without passing through a pair | — | — |
| E0031 | Type `…` refers to itself with generic arguments built from its own generic parameters | — | — |
| E0032 | Undeclared symbol `…` | The name isn't declared or imported where it's used | Check the spelling against the `candidates` the diagnostic lists, declare it, or `import` it |
| E0033 | Undeclared type `…` | The type name isn't declared or imported where it's used | Check the spelling against the `candidates`, declare the type, or `import` it |
| E0034 | The placeholder `_` can only be used as a generic argument of a function | — | — |
| E0035 | Duplicate field `…` specified | The same struct field is written twice in a struct declaration or initializer | Remove the duplicate |
| E0036 | Duplicate variant `…` in enum | — | — |
| E0037 | Variant `…` has the same discriminant as `…`, which is … | — | — |
| E0038 | Undeclared field `…` used in generic parameter | — | — |
| E0039 | Expected … generic arguments, but found … | — | — |
| E0040 | Missing generic arguments for `…`, which aren't inferred from its fields; specify them explicitly, e.g. `…` | — | — |
| E0041 | Cannot assign `…` to `…`, since they are incompatible | The types have no values in common, so no cast exists between them | Change the value or the declared type |
| E0042 | Cannot assign `…` to `…` without a cast, since they are semantically different | The types are semantically different, so assigning needs an explicit cast | Convert the value with `as` |
| E0043 | Cannot assign `…` to field `…` of type `…`, since the field's type is inferred from its default value; add a type annotation to the field to allow other values | — | — |
| E0044 | Cannot cast `…` to `…`, since they have different runtime representations | The cast changes the runtime representation | Use `unchecked_cast` only if you're sure the bits mean the same thing |
| E0045 | Cannot cast `…` to `…`, since `…` has no values | The target type has no values | Cast to a type that has values |
| E0046 | Cannot type guard from `…` to `…`, since they do not overlap | The guard's type and the value's type have no values in common | Guard with a type the value can actually have |
| E0047 | Match on `…` is not exhaustive, since it doesn't handle … | A `match` doesn't handle every possible value | Add an arm for the missing cases the message lists |
| E0048 | Cannot assign `…` to `…` without a type guard, since the value isn't always a valid `…` | The value's type is only valid under a type guard, and there is none here | Guard the value first (`if x is T { ... }` or `match`), or `assert` it |
| E0049 | Cannot cast `…` to `…` without a type guard, since the value isn't always a valid `…` | The value's type is only valid under a type guard, and there is none here | Guard the value first (`if x is T { ... }` or `match`), or `assert` it |
| E0050 | Cannot check if value is of deeply nested type at runtime | — | — |
| E0051 | Cannot check if value is of this type at runtime, since the check would be too large | — | — |
| E0052 | Comparing `…` to `…` is too complex | — | — |
| E0053 | Cannot check if value is of recursive type at runtime | — | — |
| E0054 | Cannot check if value is a function at runtime, since how a function is represented differs between debug and release builds | — | — |
| E0055 | Cannot check if value is of generic type at runtime | — | — |
| E0056 | Cannot use `…` operator with `…` and `…` | The operator doesn't exist for these operand types | Cast the operands, or use an operator that exists for them |
| E0057 | Cannot use `…` operator with `…` | The operator doesn't exist for these operand types | Cast the operands, or use an operator that exists for them |
| E0058 | Let bindings must have a value, since they cannot be reassigned | A `let` without a value, which can't be reassigned later | Give it a value |
| E0059 | Cannot end a statement's block with a value, since it isn't used; end it with a statement such as `return` or `raise` instead | — | — |
| E0060 | Cannot use a value as an arm of a `match` statement, since it isn't used; use a block instead | — | — |
| E0061 | Expected an `else` branch, since the value of the `if` is used | An `if` expression without an `else` branch, which needs one to have a value | Add `else { ... }`, or make the `if` a statement |
| E0062 | Cannot use `inline` on a statement that can return when more than one of its branches continues after it, since each of them would evaluate the rest of the block; remove `inline` | — | — |
| E0063 | Cannot use a `return` statement here, end the block with an expression instead | — | — |
| E0064 | Cannot use a `return` statement inside of an expression block, since it would only exit the block rather than the function | — | — |
| E0065 | Block does not return a value | A function can reach its end without returning a value | Return or `raise` on every path, or end in an expression |
| E0066 | Unknown field `…` on type `…` | The type has no field with that name | Use one of the fields the `candidates` list, or declare the field |
| E0067 | Path separator `::` is not allowed in the first segment | — | — |
| E0068 | Cannot subpath non-module symbol `…` | A `::` path continues after a name that isn't a module (enum variant paths like `E::A` are fine) | Use the item directly, or import it from a module |
| E0069 | Cannot reference private symbol `…` in module `…` | The item isn't exported from its module | Add `export` to its declaration, or import it from where it's visible |
| E0070 | Cannot reference private type `…` in module `…` | The item isn't exported from its module | Add `export` to its declaration, or import it from where it's visible |
| E0071 | Cannot re-export `…`, since it's private | — | — |
| E0072 | Expected symbol, but found type `…` | The name is a type or module, where a value was expected | Use the value with the same name, or qualify it |
| E0073 | Expected type, but found symbol `…` | The name is a value or module, where a type was expected | Use the type with the same name, or qualify it |
| E0074 | Cannot reference module `…` | A module is used where a value or type is expected | Import the item you want from it instead |
| E0075 | Cannot use builtin `…` as a value, it can only be called directly | — | — |
| E0076 | Generic arguments are not permitted on symbol references | — | — |
| E0077 | Cannot initialize non-struct type `…` | A struct initializer is written for a non-struct type | Initialize the value the type actually has |
| E0078 | Struct `…` is missing required fields: … | A struct initializer doesn't set every field without a default | Set the fields the message lists |
| E0079 | The default value of field `…` on struct `…` depends on itself | — | — |
| E0080 | A struct can only be spread at the start of an initializer, before its fields | — | — |
| E0081 | Only one struct can be spread in an initializer | — | — |
| E0082 | Cannot spread a value of type `…` in an initializer of `…`, since it isn't a `…` | — | — |
| E0083 | Cannot copy field `…` from the spread value, since its type `…` isn't assignable to `…`; specify the field instead | — | — |
| E0084 | Type of parameter cannot be inferred, it must be specified explicitly | A lambda's parameter type can't be inferred from its uses | Annotate the parameter's type |
| E0085 | Expected a function with …, but the lambda has … | — | — |
| E0086 | Cannot disambiguate between multiple functions in type `…` | — | — |
| E0087 | Cannot call non-function value with type `…` | The value isn't a function | Call a function |
| E0088 | Expected … …, but found … | A function is called with the wrong number of arguments | Pass the number the message says |
| E0089 | Cannot infer generic `…` for `…`; specify it explicitly, e.g. `…::<...>()` | — | — |
| E0090 | Expected between … and … arguments, but found … | — | — |
| E0091 | Expected an even number of arguments | — | — |
| E0092 | `…` isn't available on mainnet until hard fork 2, so it needs `hard_fork_2 = true` in `Rue.toml` or `--hard-fork-2` | — | — |
| E0093 | `…` isn't available on mainnet until hard fork 2, so it needs `hard_fork_2 = true` in `Rue.toml` or `--hard-fork-2`, but `keccak256_verify` can check a hash without it | — | — |
| E0094 | Expected one argument followed by an even number of additional arguments | — | — |
| E0095 | Cannot destructure non-pair parameter with type `…` | — | — |
| E0096 | Can only spread the last … | A `...` spread isn't the last item, so the items after it would be lost | Move the spread last |
| E0097 | Cannot spread a field of a `tree` struct or enum, since its fields are in a tree | — | — |
| E0098 | Cannot spread the last argument, since the function has no spread parameter | — | — |
| E0099 | The last argument must be spread, since the function has a spread parameter | A spread parameter (`...solution`) is called without `...` | Call it with a spread: `main(...[1, 2])` |
| E0100 | Spread operator cannot be used on this builtin | — | — |
| E0101 | `…` takes the list itself, so its arguments can't be spread | — | — |
| E0102 | Field `…` exists on struct `…`, but it's not present in the underlying type | The field exists on the struct, but its underlying type doesn't have it (bindings, field access and struct spreads all report this) | Use a field the underlying type has, or remove it |
| E0103 | Cannot destructure type `…` into a pair | — | — |
| E0104 | Cannot index `…`, since only bytes can be indexed. Indexing a list would hide the cost of walking to the item, so destructure it or use `.first` and `.rest` instead | Only bytes can be indexed or sliced; pairs are walked with `.first` and `.rest` | Destructure the pair, or index bytes |
| E0105 | A slice needs a start or an end, since `[..]` would be all of the value | — | — |
| E0106 | Function `…` cannot be inline, since it references itself | — | — |
| E0107 | Constant `…` references itself | — | — |
| E0108 | Const expression depends on runtime value `…` | — | — |
| E0109 | Const expression failed to evaluate: … | — | — |
| E0110 | Const expression exceeded the compile-time cost limit of … | — | — |
| E0111 | Const expression depends on itself | — | — |
| E0112 | Generated code is nested too deeply, since the limit is … levels | The program is nested too deeply to compile | Split it into functions |
| E0113 | Unresolved import `…` | The imported name isn't exported by the module in the path | Use one of the `candidates` the diagnostic lists, or check the path |
| E0114 | Internal compiler error: the imports didn't settle within … passes | — | — |
| E0115 | Unresolved `super`, there is no parent module | `super` at the top level, which has no parent module | Use `project::` for the project root instead |
| E0116 | Cannot use `super` after named import | — | — |
| E0117 | Cannot end path in `super` | — | — |
| E0118 | `project` can only be used at the start of a path | — | — |
| E0119 | Cannot end path in `project` | — | — |
| E0120 | `…` is ambiguous, since glob imports bring in different items with this name | Two imports bring in the same name | Qualify the use with the module path, or remove one import |
| E0121 | `…` is ambiguous, since it was found outside of this module, but an import here brings in a different item with this name | — | — |
| E0122 | a hole `?`… | A `?` hole left in the program | Replace it with a real expression of the expected type; holes never reach built code |
| E0123 | `#[curried]` can only be used on a parameter of `main`, or of an exported function | `#[curried]` was used somewhere other than a parameter of `main` or of an exported function | Move it to such a parameter, or remove it; every other parameter of an entrypoint is part of the solution. An export is accepted in any file, since the main file of a project (`main.rue` at the top of the entrypoint directory, or the file itself when it's compiled alone) can re-export it and build it as the program |
| E0124 | `#[curried]` takes no arguments | `#[curried]` was given arguments | Write `#[curried]` with no parentheses |
| E0125 | `#[curried]` parameters must come first: currying fills the parameter list from the left, so a parameter after an unmarked one is always part of the solution | A `#[curried]` parameter comes after an unmarked one, but currying fills the parameter list from the left | Move the marked parameters before the unmarked ones |
| E0126 | `#[curried]` can't mark a spread parameter: the solution is always part of the rest | A spread parameter (`...args`) was marked `#[curried]`, but the solution is always part of the rest | Remove the marker from the spread parameter |
