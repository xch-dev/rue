use std::fmt;

use thiserror::Error;

use crate::{AttributeLevel, ForbiddenBy, Lint, LintGroup};

/// What a spread operator that isn't on the last item was applied to.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SpreadTarget {
    ListItem,
    Argument,
    Parameter,
    Field,
}

impl fmt::Display for SpreadTarget {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(match self {
            Self::ListItem => "item in a list",
            Self::Argument => "argument",
            Self::Parameter => "parameter",
            Self::Field => "field",
        })
    }
}

#[derive(Debug, Clone, Error)]
pub enum DiagnosticKind {
    /// A diagnostic reported by a lint, whose severity depends on the lint's configured level.
    #[error("{message}")]
    Lint { lint: Lint, message: String },

    #[error("Unknown `{0}`")]
    UnknownToken(String),

    #[error("Attributes can only be used on items and statements")]
    MisplacedAttribute,

    #[error("Inner attributes can only be used at the start of a file or module")]
    MisplacedInnerAttribute,

    #[error("Unknown attribute `{0}`")]
    UnknownAttribute(String),

    #[error("Attribute `{0}` expects a list of lint names")]
    MissingLintNames(String),

    #[error("Cannot set lint `{lint}` to `{level}`, since it's forbidden by {forbidden_by}")]
    ForbiddenLintOverride {
        lint: Lint,
        /// The level it was set to, which can also be `expect` in an attribute.
        level: AttributeLevel,
        forbidden_by: ForbiddenBy,
    },

    #[error(
        "Cannot set lint group `{group}` to `{level}`, since `{lint}` is forbidden by {forbidden_by}"
    )]
    ForbiddenLintGroupOverride {
        group: LintGroup,
        /// The first lint in the group that's forbidden.
        lint: Lint,
        /// The level it was set to, which can also be `expect` in an attribute.
        level: AttributeLevel,
        forbidden_by: ForbiddenBy,
    },

    #[error("Expected {}, found {}", list_of(.1), .0)]
    UnexpectedToken(String, Vec<String>),

    #[error(
        "Struct initializer needs parentheses here, since a `{{` after `{0}` would start a block"
    )]
    UnparenthesizedStructInitializer(String),

    #[error("Unterminated block comment")]
    UnterminatedBlockComment,

    #[error("Unterminated string literal")]
    UnterminatedString,

    #[error("Unterminated hex literal")]
    UnterminatedHex,

    #[error("Unterminated binary literal")]
    UnterminatedBinary,

    #[error("Unterminated octal literal")]
    UnterminatedOctal,

    #[error("Unknown character escape `{0}`")]
    UnknownEscape(String),

    #[error("Invalid hex escape, which must be `\\x` followed by two hex digits")]
    InvalidHexEscape,

    #[error("Hex escape is out of range, since only ASCII characters up to `\\x7f` can be escaped")]
    HexEscapeOutOfRange,

    #[error("Invalid unicode escape, which must be `\\u{{...}}` with 1 to 6 hex digits")]
    InvalidUnicodeEscape,

    #[error(
        "Invalid unicode escape, since it isn't a code point up to `\\u{{10ffff}}` or is a surrogate"
    )]
    InvalidUnicodeCodePoint,

    #[error("Nested too deeply, since the limit is {0} levels")]
    NestingTooDeep(usize),

    #[error("Missing function body")]
    MissingFunctionBody,

    #[error("External function paths must be relative")]
    AbsoluteExternalPath,

    #[error("External function path must have a `.hex` extension")]
    InvalidExternalExtension,

    #[error("External functions cannot be loaded from this source")]
    ExternalFromNonFileSource,

    #[error("Failed to read external function: {0}")]
    ExternalFileRead(String),

    #[error("External function contains invalid hex: {0}")]
    InvalidExternalHex(String),

    #[error("External function contains invalid CLVM: {0}")]
    InvalidExternalClvm(String),

    #[error("Duplicate symbol `{0}` found in scope")]
    DuplicateSymbol(String),

    #[error("Duplicate type `{0}` found in scope")]
    DuplicateType(String),

    #[error("Type `{0}` refers to itself without passing through a pair")]
    NonContractiveType(String),

    #[error(
        "Type `{0}` refers to itself with generic arguments built from its own generic parameters"
    )]
    NonRegularType(String),

    #[error("Undeclared symbol `{0}`")]
    UndeclaredSymbol(String),

    #[error("Undeclared type `{0}`")]
    UndeclaredType(String),

    #[error("The placeholder `_` can only be used as a generic argument of a function")]
    PlaceholderType,

    #[error("Duplicate field `{0}` specified")]
    DuplicateField(String),

    #[error("Duplicate variant `{0}` in enum")]
    DuplicateVariant(String),

    #[error("Variant `{0}` has the same discriminant as `{1}`, which is {2}")]
    DuplicateDiscriminant(String, String, String),

    #[error("Undeclared field `{0}` used in generic parameter")]
    UndeclaredSubtypeField(String),

    #[error("Expected {0} generic arguments, but found {1}")]
    ExpectedGenericArguments(usize, usize),

    #[error(
        "Missing generic arguments for `{0}`, which aren't inferred from its fields; specify them explicitly, e.g. `{1}`"
    )]
    MissingInitializerGenericArguments(String, String),

    #[error("Cannot assign `{0}` to `{1}`, since they are incompatible")]
    IncompatibleType(String, String),

    #[error("Cannot assign `{0}` to `{1}` without a cast, since they are semantically different")]
    UnassignableType(String, String),

    #[error(
        "Cannot assign `{1}` to field `{0}` of type `{2}`, since the field's type is inferred from its default value; add a type annotation to the field to allow other values"
    )]
    InferredFieldType(String, String, String),

    #[error("Cannot cast `{0}` to `{1}`, since they have different runtime representations")]
    IncompatibleCast(String, String),

    #[error("Cannot cast `{0}` to `{1}`, since `{1}` has no values")]
    UninhabitedCast(String, String),

    #[error("Cannot type guard from `{0}` to `{1}`, since they do not overlap")]
    IncompatibleGuard(String, String),

    #[error("Match on `{0}` is not exhaustive, since it doesn't handle {1}")]
    NonExhaustiveMatch(String, String),

    #[error(
        "Cannot assign `{0}` to `{1}` without a type guard, since the value isn't always a valid `{1}`"
    )]
    UnguardedAssignment(String, String),

    #[error(
        "Cannot cast `{0}` to `{1}` without a type guard, since the value isn't always a valid `{1}`"
    )]
    UnguardedCast(String, String),

    #[error("Cannot check if value is of deeply nested type at runtime")]
    TypeCheckDepthExceeded,

    #[error("Cannot check if value is of this type at runtime, since the check would be too large")]
    TypeCheckTooLarge,

    #[error("Comparing `{0}` to `{1}` is too complex")]
    TypeComparisonTooComplex(String, String),

    #[error("Cannot check if value is of recursive type at runtime")]
    RecursiveTypeCheck,

    #[error(
        "Cannot check if value is a function at runtime, since how a function is represented differs between debug and release builds"
    )]
    FunctionTypeCheck,

    #[error("Cannot check if value is of generic type at runtime")]
    GenericTypeCheck,

    #[error("Cannot use `{0}` operator with `{1}` and `{2}`")]
    IncompatibleBinaryOp(String, String, String),

    #[error("Cannot use `{0}` operator with `{1}`")]
    IncompatibleUnaryOp(String, String),

    #[error("Let bindings must have a value, since they cannot be reassigned")]
    MissingLetValue,

    #[error(
        "Cannot end a statement's block with a value, since it isn't used; end it with a statement such as `return` or `raise` instead"
    )]
    UnexpectedImplicitReturn,

    #[error(
        "Cannot use a value as an arm of a `match` statement, since it isn't used; use a block instead"
    )]
    StatementMatchArmValue,

    #[error("Expected an `else` branch, since the value of the `if` is used")]
    MissingElse,

    #[error(
        "Cannot use `inline` on a statement that can return when more than one of its branches continues after it, since each of them would evaluate the rest of the block; remove `inline`"
    )]
    InlineStatementSharedRest,

    #[error("Cannot use a `return` statement here, end the block with an expression instead")]
    UnexpectedExplicitReturn,

    #[error(
        "Cannot use a `return` statement inside of an expression block, since it would only exit the block rather than the function"
    )]
    ReturnInExpressionBlock,

    #[error("Block does not return a value")]
    MissingReturn,

    #[error("Unknown field `{0}` on type `{1}`")]
    UnknownField(String, String),

    #[error("Path separator `::` is not allowed in the first segment")]
    PathSeparatorInFirstSegment,

    #[error("Cannot subpath non-module symbol `{0}`")]
    SubpathNotSupported(String),

    #[error("Cannot reference private symbol `{0}` in module `{1}`")]
    PrivateSymbol(String, String),

    #[error("Cannot reference private type `{0}` in module `{1}`")]
    PrivateType(String, String),

    #[error("Cannot re-export `{0}`, since it's private")]
    PrivateReexport(String),

    #[error("Expected symbol, but found type `{0}`")]
    ExpectedSymbol(String),

    #[error("Expected type, but found symbol `{0}`")]
    ExpectedType(String),

    #[error("Cannot reference module `{0}`")]
    CannotReferenceModule(String),

    #[error("Cannot use builtin `{0}` as a value, it can only be called directly")]
    CannotReferenceBuiltin(String),

    #[error("Generic arguments are not permitted on symbol references")]
    GenericArgumentsOnSymbolReference,

    #[error("Cannot initialize non-struct type `{0}`")]
    NonStructInitializer(String),

    #[error("Struct `{0}` is missing required fields: {1}")]
    MissingRequiredFields(String, String),

    #[error("The default value of field `{0}` on struct `{1}` depends on itself")]
    RecursiveFieldDefault(String, String),

    #[error("A struct can only be spread at the start of an initializer, before its fields")]
    MisplacedStructSpread,

    #[error("Only one struct can be spread in an initializer")]
    DuplicateStructSpread,

    #[error(
        "Cannot spread a value of type `{0}` in an initializer of `{1}`, since it isn't a `{1}`"
    )]
    StructSpreadType(String, String),

    #[error(
        "Cannot copy field `{0}` from the spread value, since its type `{1}` isn't assignable to `{2}`; specify the field instead"
    )]
    StructSpreadFieldType(String, String, String),

    #[error("Type of parameter cannot be inferred, it must be specified explicitly")]
    CannotInferParameterType,

    #[error(
        "Expected a function with {expected}, but the lambda has {found}",
        expected = parameters(*.0),
        found = parameters(*.1)
    )]
    LambdaParameterCount(usize, usize),

    #[error("Cannot disambiguate between multiple functions in type `{0}`")]
    CannotDisambiguateFunctionTypes(String),

    #[error("Cannot call non-function value with type `{0}`")]
    InvalidFunctionCall(String),

    #[error("Expected {0} {noun}, but found {1}", noun = if *.0 == 1 { "argument" } else { "arguments" })]
    ExpectedArguments(usize, usize),

    #[error("Cannot infer generic `{0}` for `{1}`; specify it explicitly, e.g. `{1}::<...>()`")]
    CannotInferGeneric(String, String),

    #[error("Expected between {0} and {1} arguments, but found {2}")]
    ExpectedArgumentsBetween(usize, usize, usize),

    #[error("Expected an even number of arguments")]
    ExpectedEvenArguments,

    #[error(
        "`{0}` isn't available on mainnet until hard fork 2, so it needs `hard_fork_2 = true` in `Rue.toml` or `--hard-fork-2`"
    )]
    RequiresHardFork2(String),

    #[error(
        "`{0}` isn't available on mainnet until hard fork 2, so it needs `hard_fork_2 = true` in `Rue.toml` or `--hard-fork-2`, but `keccak256_verify` can check a hash without it"
    )]
    KeccakRequiresHardFork2(String),

    #[error("Expected one argument followed by an even number of additional arguments")]
    ExpectedOneArgumentEvenAdditional,

    #[error("Cannot destructure non-pair parameter with type `{0}`")]
    CannotDestructureParameter(String),

    #[error("Can only spread the last {0}")]
    NonFinalSpread(SpreadTarget),

    #[error("Cannot spread a field of a `tree` struct or enum, since its fields are in a tree")]
    TreeFieldSpread,

    #[error("Cannot spread the last argument, since the function has no spread parameter")]
    UnexpectedSpread,

    #[error("The last argument must be spread, since the function has a spread parameter")]
    MissingSpread,

    #[error("Spread operator cannot be used on this builtin")]
    InvalidSpreadBuiltin,

    #[error("`{0}` takes the list itself, so its arguments can't be spread")]
    SpreadListBuiltin(String),

    #[error("Field `{0}` exists on struct `{1}`, but it's not present in the underlying type")]
    MissingField(String, String),

    #[error("Cannot destructure type `{0}` into a pair")]
    CannotDestructurePair(String),

    #[error(
        "Cannot index `{0}`, since only bytes can be indexed. Indexing a list would hide the cost of walking to the item, so destructure it or use `.first` and `.rest` instead"
    )]
    CannotIndexPair(String),

    #[error("A slice needs a start or an end, since `[..]` would be all of the value")]
    SliceWithoutBounds,

    #[error("Function `{0}` cannot be inline, since it references itself")]
    RecursiveInlineFunction(String),

    #[error("Constant `{0}` references itself")]
    RecursiveConstant(String),

    #[error("Const expression depends on runtime value `{0}`")]
    ConstRuntimeDependency(String),

    #[error("Const expression failed to evaluate: {0}")]
    ConstEvalFailed(String),

    #[error("Const expression exceeded the compile-time cost limit of {0}")]
    ConstEvalCostExceeded(u64),

    #[error("Const expression depends on itself")]
    RecursiveConstExpr,

    #[error("Generated code is nested too deeply, since the limit is {0} levels")]
    LoweringTooDeep(usize),

    #[error("Unresolved import `{0}`")]
    UnresolvedImport(String),

    #[error("Internal compiler error: the imports didn't settle within {0} passes")]
    ImportPassLimit(usize),

    #[error("Unresolved `super`, there is no parent module")]
    UnresolvedSuper,

    #[error("Cannot use `super` after named import")]
    SuperAfterNamedImport,

    #[error("Cannot end path in `super`")]
    SuperAtEnd,

    #[error("`project` can only be used at the start of a path")]
    ProjectNotAtStart,

    #[error("Cannot end path in `project`")]
    ProjectAtEnd,

    #[error("`{0}` is ambiguous, since glob imports bring in different items with this name")]
    AmbiguousImport(String),

    #[error(
        "`{0}` is ambiguous, since it was found outside of this module, but an import here brings in a different item with this name"
    )]
    AmbiguousOuterImport(String),
}

impl DiagnosticKind {
    /// A stable code for this kind of diagnostic, which `--format json` prints. Lint diagnostics
    /// use the lint's stable name as their code; every other kind has an `E` code, assigned in
    /// declaration order and pinned by the `codes_are_stable_and_unique` test, so a code only
    /// changes when a variant is added, removed or reordered on purpose.
    pub fn code(&self) -> &'static str {
        match self {
            Self::Lint { lint, .. } => lint.name(),
            Self::UnknownToken(..) => "E0001",
            Self::MisplacedAttribute => "E0002",
            Self::MisplacedInnerAttribute => "E0003",
            Self::UnknownAttribute(..) => "E0004",
            Self::MissingLintNames(..) => "E0005",
            Self::ForbiddenLintOverride { .. } => "E0006",
            Self::ForbiddenLintGroupOverride { .. } => "E0007",
            Self::UnexpectedToken(..) => "E0008",
            Self::UnparenthesizedStructInitializer(..) => "E0009",
            Self::UnterminatedBlockComment => "E0010",
            Self::UnterminatedString => "E0011",
            Self::UnterminatedHex => "E0012",
            Self::UnterminatedBinary => "E0013",
            Self::UnterminatedOctal => "E0014",
            Self::UnknownEscape(..) => "E0015",
            Self::InvalidHexEscape => "E0016",
            Self::HexEscapeOutOfRange => "E0017",
            Self::InvalidUnicodeEscape => "E0018",
            Self::InvalidUnicodeCodePoint => "E0019",
            Self::NestingTooDeep(..) => "E0020",
            Self::MissingFunctionBody => "E0021",
            Self::AbsoluteExternalPath => "E0022",
            Self::InvalidExternalExtension => "E0023",
            Self::ExternalFromNonFileSource => "E0024",
            Self::ExternalFileRead(..) => "E0025",
            Self::InvalidExternalHex(..) => "E0026",
            Self::InvalidExternalClvm(..) => "E0027",
            Self::DuplicateSymbol(..) => "E0028",
            Self::DuplicateType(..) => "E0029",
            Self::NonContractiveType(..) => "E0030",
            Self::NonRegularType(..) => "E0031",
            Self::UndeclaredSymbol(..) => "E0032",
            Self::UndeclaredType(..) => "E0033",
            Self::PlaceholderType => "E0034",
            Self::DuplicateField(..) => "E0035",
            Self::DuplicateVariant(..) => "E0036",
            Self::DuplicateDiscriminant(..) => "E0037",
            Self::UndeclaredSubtypeField(..) => "E0038",
            Self::ExpectedGenericArguments(..) => "E0039",
            Self::MissingInitializerGenericArguments(..) => "E0040",
            Self::IncompatibleType(..) => "E0041",
            Self::UnassignableType(..) => "E0042",
            Self::InferredFieldType(..) => "E0043",
            Self::IncompatibleCast(..) => "E0044",
            Self::UninhabitedCast(..) => "E0045",
            Self::IncompatibleGuard(..) => "E0046",
            Self::NonExhaustiveMatch(..) => "E0047",
            Self::UnguardedAssignment(..) => "E0048",
            Self::UnguardedCast(..) => "E0049",
            Self::TypeCheckDepthExceeded => "E0050",
            Self::TypeCheckTooLarge => "E0051",
            Self::TypeComparisonTooComplex(..) => "E0052",
            Self::RecursiveTypeCheck => "E0053",
            Self::FunctionTypeCheck => "E0054",
            Self::GenericTypeCheck => "E0055",
            Self::IncompatibleBinaryOp(..) => "E0056",
            Self::IncompatibleUnaryOp(..) => "E0057",
            Self::MissingLetValue => "E0058",
            Self::UnexpectedImplicitReturn => "E0059",
            Self::StatementMatchArmValue => "E0060",
            Self::MissingElse => "E0061",
            Self::InlineStatementSharedRest => "E0062",
            Self::UnexpectedExplicitReturn => "E0063",
            Self::ReturnInExpressionBlock => "E0064",
            Self::MissingReturn => "E0065",
            Self::UnknownField(..) => "E0066",
            Self::PathSeparatorInFirstSegment => "E0067",
            Self::SubpathNotSupported(..) => "E0068",
            Self::PrivateSymbol(..) => "E0069",
            Self::PrivateType(..) => "E0070",
            Self::PrivateReexport(..) => "E0071",
            Self::ExpectedSymbol(..) => "E0072",
            Self::ExpectedType(..) => "E0073",
            Self::CannotReferenceModule(..) => "E0074",
            Self::CannotReferenceBuiltin(..) => "E0075",
            Self::GenericArgumentsOnSymbolReference => "E0076",
            Self::NonStructInitializer(..) => "E0077",
            Self::MissingRequiredFields(..) => "E0078",
            Self::RecursiveFieldDefault(..) => "E0079",
            Self::MisplacedStructSpread => "E0080",
            Self::DuplicateStructSpread => "E0081",
            Self::StructSpreadType(..) => "E0082",
            Self::StructSpreadFieldType(..) => "E0083",
            Self::CannotInferParameterType => "E0084",
            Self::LambdaParameterCount(..) => "E0085",
            Self::CannotDisambiguateFunctionTypes(..) => "E0086",
            Self::InvalidFunctionCall(..) => "E0087",
            Self::ExpectedArguments(..) => "E0088",
            Self::CannotInferGeneric(..) => "E0089",
            Self::ExpectedArgumentsBetween(..) => "E0090",
            Self::ExpectedEvenArguments => "E0091",
            Self::RequiresHardFork2(..) => "E0092",
            Self::KeccakRequiresHardFork2(..) => "E0093",
            Self::ExpectedOneArgumentEvenAdditional => "E0094",
            Self::CannotDestructureParameter(..) => "E0095",
            Self::NonFinalSpread(..) => "E0096",
            Self::TreeFieldSpread => "E0097",
            Self::UnexpectedSpread => "E0098",
            Self::MissingSpread => "E0099",
            Self::InvalidSpreadBuiltin => "E0100",
            Self::SpreadListBuiltin(..) => "E0101",
            Self::MissingField(..) => "E0102",
            Self::CannotDestructurePair(..) => "E0103",
            Self::CannotIndexPair(..) => "E0104",
            Self::SliceWithoutBounds => "E0105",
            Self::RecursiveInlineFunction(..) => "E0106",
            Self::RecursiveConstant(..) => "E0107",
            Self::ConstRuntimeDependency(..) => "E0108",
            Self::ConstEvalFailed(..) => "E0109",
            Self::ConstEvalCostExceeded(..) => "E0110",
            Self::RecursiveConstExpr => "E0111",
            Self::LoweringTooDeep(..) => "E0112",
            Self::UnresolvedImport(..) => "E0113",
            Self::ImportPassLimit(..) => "E0114",
            Self::UnresolvedSuper => "E0115",
            Self::SuperAfterNamedImport => "E0116",
            Self::SuperAtEnd => "E0117",
            Self::ProjectNotAtStart => "E0118",
            Self::ProjectAtEnd => "E0119",
            Self::AmbiguousImport(..) => "E0120",
            Self::AmbiguousOuterImport(..) => "E0121",
        }
    }

    /// The lint this diagnostic was reported by, if any. Diagnostics that aren't lints are errors.
    pub fn lint(&self) -> Option<Lint> {
        match self {
            Self::Lint { lint, .. } => Some(*lint),
            _ => None,
        }
    }
}

fn list_of(kinds: &[String]) -> String {
    match kinds.len() {
        0 => "nothing".to_string(),
        1 => kinds[0].clone(),
        _ => format!(
            "one of {}",
            kinds
                .iter()
                .map(ToString::to_string)
                .collect::<Vec<_>>()
                .join(", ")
        ),
    }
}

/// A number of parameters, such as `1 parameter` or `2 parameters`.
fn parameters(count: usize) -> String {
    if count == 1 {
        "1 parameter".to_string()
    } else {
        format!("{count} parameters")
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn codes_are_stable_and_unique() {
        // Every kind has the code it was assigned when this test was written, and no two kinds
        // share a code, so a code always names one kind. Adding a variant adds a line here.
        let expected: &[(&str, DiagnosticKind, &str)] = &[
            (
                "Lint",
                DiagnosticKind::Lint {
                    lint: Lint::ALL[0],
                    message: String::new(),
                },
                Lint::ALL[0].name(),
            ),
            (
                "UnknownToken",
                DiagnosticKind::UnknownToken(String::new()),
                "E0001",
            ),
            (
                "MisplacedAttribute",
                DiagnosticKind::MisplacedAttribute,
                "E0002",
            ),
            (
                "MisplacedInnerAttribute",
                DiagnosticKind::MisplacedInnerAttribute,
                "E0003",
            ),
            (
                "UnknownAttribute",
                DiagnosticKind::UnknownAttribute(String::new()),
                "E0004",
            ),
            (
                "MissingLintNames",
                DiagnosticKind::MissingLintNames(String::new()),
                "E0005",
            ),
            (
                "ForbiddenLintOverride",
                DiagnosticKind::ForbiddenLintOverride {
                    lint: Lint::ALL[0],
                    level: AttributeLevel::Expect,
                    forbidden_by: ForbiddenBy::Project,
                },
                "E0006",
            ),
            (
                "ForbiddenLintGroupOverride",
                DiagnosticKind::ForbiddenLintGroupOverride {
                    group: LintGroup::ALL[0],
                    lint: Lint::ALL[0],
                    level: AttributeLevel::Expect,
                    forbidden_by: ForbiddenBy::Project,
                },
                "E0007",
            ),
            (
                "UnexpectedToken",
                DiagnosticKind::UnexpectedToken(String::new(), Vec::new()),
                "E0008",
            ),
            (
                "UnparenthesizedStructInitializer",
                DiagnosticKind::UnparenthesizedStructInitializer(String::new()),
                "E0009",
            ),
            (
                "UnterminatedBlockComment",
                DiagnosticKind::UnterminatedBlockComment,
                "E0010",
            ),
            (
                "UnterminatedString",
                DiagnosticKind::UnterminatedString,
                "E0011",
            ),
            ("UnterminatedHex", DiagnosticKind::UnterminatedHex, "E0012"),
            (
                "UnterminatedBinary",
                DiagnosticKind::UnterminatedBinary,
                "E0013",
            ),
            (
                "UnterminatedOctal",
                DiagnosticKind::UnterminatedOctal,
                "E0014",
            ),
            (
                "UnknownEscape",
                DiagnosticKind::UnknownEscape(String::new()),
                "E0015",
            ),
            (
                "InvalidHexEscape",
                DiagnosticKind::InvalidHexEscape,
                "E0016",
            ),
            (
                "HexEscapeOutOfRange",
                DiagnosticKind::HexEscapeOutOfRange,
                "E0017",
            ),
            (
                "InvalidUnicodeEscape",
                DiagnosticKind::InvalidUnicodeEscape,
                "E0018",
            ),
            (
                "InvalidUnicodeCodePoint",
                DiagnosticKind::InvalidUnicodeCodePoint,
                "E0019",
            ),
            ("NestingTooDeep", DiagnosticKind::NestingTooDeep(0), "E0020"),
            (
                "MissingFunctionBody",
                DiagnosticKind::MissingFunctionBody,
                "E0021",
            ),
            (
                "AbsoluteExternalPath",
                DiagnosticKind::AbsoluteExternalPath,
                "E0022",
            ),
            (
                "InvalidExternalExtension",
                DiagnosticKind::InvalidExternalExtension,
                "E0023",
            ),
            (
                "ExternalFromNonFileSource",
                DiagnosticKind::ExternalFromNonFileSource,
                "E0024",
            ),
            (
                "ExternalFileRead",
                DiagnosticKind::ExternalFileRead(String::new()),
                "E0025",
            ),
            (
                "InvalidExternalHex",
                DiagnosticKind::InvalidExternalHex(String::new()),
                "E0026",
            ),
            (
                "InvalidExternalClvm",
                DiagnosticKind::InvalidExternalClvm(String::new()),
                "E0027",
            ),
            (
                "DuplicateSymbol",
                DiagnosticKind::DuplicateSymbol(String::new()),
                "E0028",
            ),
            (
                "DuplicateType",
                DiagnosticKind::DuplicateType(String::new()),
                "E0029",
            ),
            (
                "NonContractiveType",
                DiagnosticKind::NonContractiveType(String::new()),
                "E0030",
            ),
            (
                "NonRegularType",
                DiagnosticKind::NonRegularType(String::new()),
                "E0031",
            ),
            (
                "UndeclaredSymbol",
                DiagnosticKind::UndeclaredSymbol(String::new()),
                "E0032",
            ),
            (
                "UndeclaredType",
                DiagnosticKind::UndeclaredType(String::new()),
                "E0033",
            ),
            ("PlaceholderType", DiagnosticKind::PlaceholderType, "E0034"),
            (
                "DuplicateField",
                DiagnosticKind::DuplicateField(String::new()),
                "E0035",
            ),
            (
                "DuplicateVariant",
                DiagnosticKind::DuplicateVariant(String::new()),
                "E0036",
            ),
            (
                "DuplicateDiscriminant",
                DiagnosticKind::DuplicateDiscriminant(String::new(), String::new(), String::new()),
                "E0037",
            ),
            (
                "UndeclaredSubtypeField",
                DiagnosticKind::UndeclaredSubtypeField(String::new()),
                "E0038",
            ),
            (
                "ExpectedGenericArguments",
                DiagnosticKind::ExpectedGenericArguments(0, 0),
                "E0039",
            ),
            (
                "MissingInitializerGenericArguments",
                DiagnosticKind::MissingInitializerGenericArguments(String::new(), String::new()),
                "E0040",
            ),
            (
                "IncompatibleType",
                DiagnosticKind::IncompatibleType(String::new(), String::new()),
                "E0041",
            ),
            (
                "UnassignableType",
                DiagnosticKind::UnassignableType(String::new(), String::new()),
                "E0042",
            ),
            (
                "InferredFieldType",
                DiagnosticKind::InferredFieldType(String::new(), String::new(), String::new()),
                "E0043",
            ),
            (
                "IncompatibleCast",
                DiagnosticKind::IncompatibleCast(String::new(), String::new()),
                "E0044",
            ),
            (
                "UninhabitedCast",
                DiagnosticKind::UninhabitedCast(String::new(), String::new()),
                "E0045",
            ),
            (
                "IncompatibleGuard",
                DiagnosticKind::IncompatibleGuard(String::new(), String::new()),
                "E0046",
            ),
            (
                "NonExhaustiveMatch",
                DiagnosticKind::NonExhaustiveMatch(String::new(), String::new()),
                "E0047",
            ),
            (
                "UnguardedAssignment",
                DiagnosticKind::UnguardedAssignment(String::new(), String::new()),
                "E0048",
            ),
            (
                "UnguardedCast",
                DiagnosticKind::UnguardedCast(String::new(), String::new()),
                "E0049",
            ),
            (
                "TypeCheckDepthExceeded",
                DiagnosticKind::TypeCheckDepthExceeded,
                "E0050",
            ),
            (
                "TypeCheckTooLarge",
                DiagnosticKind::TypeCheckTooLarge,
                "E0051",
            ),
            (
                "TypeComparisonTooComplex",
                DiagnosticKind::TypeComparisonTooComplex(String::new(), String::new()),
                "E0052",
            ),
            (
                "RecursiveTypeCheck",
                DiagnosticKind::RecursiveTypeCheck,
                "E0053",
            ),
            (
                "FunctionTypeCheck",
                DiagnosticKind::FunctionTypeCheck,
                "E0054",
            ),
            (
                "GenericTypeCheck",
                DiagnosticKind::GenericTypeCheck,
                "E0055",
            ),
            (
                "IncompatibleBinaryOp",
                DiagnosticKind::IncompatibleBinaryOp(String::new(), String::new(), String::new()),
                "E0056",
            ),
            (
                "IncompatibleUnaryOp",
                DiagnosticKind::IncompatibleUnaryOp(String::new(), String::new()),
                "E0057",
            ),
            ("MissingLetValue", DiagnosticKind::MissingLetValue, "E0058"),
            (
                "UnexpectedImplicitReturn",
                DiagnosticKind::UnexpectedImplicitReturn,
                "E0059",
            ),
            (
                "StatementMatchArmValue",
                DiagnosticKind::StatementMatchArmValue,
                "E0060",
            ),
            ("MissingElse", DiagnosticKind::MissingElse, "E0061"),
            (
                "InlineStatementSharedRest",
                DiagnosticKind::InlineStatementSharedRest,
                "E0062",
            ),
            (
                "UnexpectedExplicitReturn",
                DiagnosticKind::UnexpectedExplicitReturn,
                "E0063",
            ),
            (
                "ReturnInExpressionBlock",
                DiagnosticKind::ReturnInExpressionBlock,
                "E0064",
            ),
            ("MissingReturn", DiagnosticKind::MissingReturn, "E0065"),
            (
                "UnknownField",
                DiagnosticKind::UnknownField(String::new(), String::new()),
                "E0066",
            ),
            (
                "PathSeparatorInFirstSegment",
                DiagnosticKind::PathSeparatorInFirstSegment,
                "E0067",
            ),
            (
                "SubpathNotSupported",
                DiagnosticKind::SubpathNotSupported(String::new()),
                "E0068",
            ),
            (
                "PrivateSymbol",
                DiagnosticKind::PrivateSymbol(String::new(), String::new()),
                "E0069",
            ),
            (
                "PrivateType",
                DiagnosticKind::PrivateType(String::new(), String::new()),
                "E0070",
            ),
            (
                "PrivateReexport",
                DiagnosticKind::PrivateReexport(String::new()),
                "E0071",
            ),
            (
                "ExpectedSymbol",
                DiagnosticKind::ExpectedSymbol(String::new()),
                "E0072",
            ),
            (
                "ExpectedType",
                DiagnosticKind::ExpectedType(String::new()),
                "E0073",
            ),
            (
                "CannotReferenceModule",
                DiagnosticKind::CannotReferenceModule(String::new()),
                "E0074",
            ),
            (
                "CannotReferenceBuiltin",
                DiagnosticKind::CannotReferenceBuiltin(String::new()),
                "E0075",
            ),
            (
                "GenericArgumentsOnSymbolReference",
                DiagnosticKind::GenericArgumentsOnSymbolReference,
                "E0076",
            ),
            (
                "NonStructInitializer",
                DiagnosticKind::NonStructInitializer(String::new()),
                "E0077",
            ),
            (
                "MissingRequiredFields",
                DiagnosticKind::MissingRequiredFields(String::new(), String::new()),
                "E0078",
            ),
            (
                "RecursiveFieldDefault",
                DiagnosticKind::RecursiveFieldDefault(String::new(), String::new()),
                "E0079",
            ),
            (
                "MisplacedStructSpread",
                DiagnosticKind::MisplacedStructSpread,
                "E0080",
            ),
            (
                "DuplicateStructSpread",
                DiagnosticKind::DuplicateStructSpread,
                "E0081",
            ),
            (
                "StructSpreadType",
                DiagnosticKind::StructSpreadType(String::new(), String::new()),
                "E0082",
            ),
            (
                "StructSpreadFieldType",
                DiagnosticKind::StructSpreadFieldType(String::new(), String::new(), String::new()),
                "E0083",
            ),
            (
                "CannotInferParameterType",
                DiagnosticKind::CannotInferParameterType,
                "E0084",
            ),
            (
                "LambdaParameterCount",
                DiagnosticKind::LambdaParameterCount(0, 0),
                "E0085",
            ),
            (
                "CannotDisambiguateFunctionTypes",
                DiagnosticKind::CannotDisambiguateFunctionTypes(String::new()),
                "E0086",
            ),
            (
                "InvalidFunctionCall",
                DiagnosticKind::InvalidFunctionCall(String::new()),
                "E0087",
            ),
            (
                "ExpectedArguments",
                DiagnosticKind::ExpectedArguments(0, 0),
                "E0088",
            ),
            (
                "CannotInferGeneric",
                DiagnosticKind::CannotInferGeneric(String::new(), String::new()),
                "E0089",
            ),
            (
                "ExpectedArgumentsBetween",
                DiagnosticKind::ExpectedArgumentsBetween(0, 0, 0),
                "E0090",
            ),
            (
                "ExpectedEvenArguments",
                DiagnosticKind::ExpectedEvenArguments,
                "E0091",
            ),
            (
                "RequiresHardFork2",
                DiagnosticKind::RequiresHardFork2(String::new()),
                "E0092",
            ),
            (
                "KeccakRequiresHardFork2",
                DiagnosticKind::KeccakRequiresHardFork2(String::new()),
                "E0093",
            ),
            (
                "ExpectedOneArgumentEvenAdditional",
                DiagnosticKind::ExpectedOneArgumentEvenAdditional,
                "E0094",
            ),
            (
                "CannotDestructureParameter",
                DiagnosticKind::CannotDestructureParameter(String::new()),
                "E0095",
            ),
            (
                "NonFinalSpread",
                DiagnosticKind::NonFinalSpread(SpreadTarget::ListItem),
                "E0096",
            ),
            ("TreeFieldSpread", DiagnosticKind::TreeFieldSpread, "E0097"),
            (
                "UnexpectedSpread",
                DiagnosticKind::UnexpectedSpread,
                "E0098",
            ),
            ("MissingSpread", DiagnosticKind::MissingSpread, "E0099"),
            (
                "InvalidSpreadBuiltin",
                DiagnosticKind::InvalidSpreadBuiltin,
                "E0100",
            ),
            (
                "SpreadListBuiltin",
                DiagnosticKind::SpreadListBuiltin(String::new()),
                "E0101",
            ),
            (
                "MissingField",
                DiagnosticKind::MissingField(String::new(), String::new()),
                "E0102",
            ),
            (
                "CannotDestructurePair",
                DiagnosticKind::CannotDestructurePair(String::new()),
                "E0103",
            ),
            (
                "CannotIndexPair",
                DiagnosticKind::CannotIndexPair(String::new()),
                "E0104",
            ),
            (
                "SliceWithoutBounds",
                DiagnosticKind::SliceWithoutBounds,
                "E0105",
            ),
            (
                "RecursiveInlineFunction",
                DiagnosticKind::RecursiveInlineFunction(String::new()),
                "E0106",
            ),
            (
                "RecursiveConstant",
                DiagnosticKind::RecursiveConstant(String::new()),
                "E0107",
            ),
            (
                "ConstRuntimeDependency",
                DiagnosticKind::ConstRuntimeDependency(String::new()),
                "E0108",
            ),
            (
                "ConstEvalFailed",
                DiagnosticKind::ConstEvalFailed(String::new()),
                "E0109",
            ),
            (
                "ConstEvalCostExceeded",
                DiagnosticKind::ConstEvalCostExceeded(0),
                "E0110",
            ),
            (
                "RecursiveConstExpr",
                DiagnosticKind::RecursiveConstExpr,
                "E0111",
            ),
            (
                "LoweringTooDeep",
                DiagnosticKind::LoweringTooDeep(0),
                "E0112",
            ),
            (
                "UnresolvedImport",
                DiagnosticKind::UnresolvedImport(String::new()),
                "E0113",
            ),
            (
                "ImportPassLimit",
                DiagnosticKind::ImportPassLimit(0),
                "E0114",
            ),
            ("UnresolvedSuper", DiagnosticKind::UnresolvedSuper, "E0115"),
            (
                "SuperAfterNamedImport",
                DiagnosticKind::SuperAfterNamedImport,
                "E0116",
            ),
            ("SuperAtEnd", DiagnosticKind::SuperAtEnd, "E0117"),
            (
                "ProjectNotAtStart",
                DiagnosticKind::ProjectNotAtStart,
                "E0118",
            ),
            ("ProjectAtEnd", DiagnosticKind::ProjectAtEnd, "E0119"),
            (
                "AmbiguousImport",
                DiagnosticKind::AmbiguousImport(String::new()),
                "E0120",
            ),
            (
                "AmbiguousOuterImport",
                DiagnosticKind::AmbiguousOuterImport(String::new()),
                "E0121",
            ),
        ];

        let codes: Vec<&str> = expected
            .iter()
            .map(|&(name, ref kind, code)| {
                assert_eq!(kind.code(), code, "the code of `{name}` changed");
                code
            })
            .collect();

        let mut unique = codes.clone();
        unique.sort_unstable();
        unique.dedup();
        assert_eq!(unique.len(), codes.len(), "two kinds share a code");
    }
}
