use derive_more::Display;
use num_derive::{FromPrimitive, ToPrimitive};

#[derive(
    Debug, Display, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, ToPrimitive, FromPrimitive,
)]
pub enum SyntaxKind {
    // Trivia
    #[display("whitespace")]
    Whitespace,

    #[display("line comment")]
    LineComment,

    #[display("block comment")]
    BlockComment,

    // Literals
    #[display("string literal")]
    String,

    #[display("hex literal")]
    Hex,

    #[display("binary literal")]
    Binary,

    #[display("octal literal")]
    Octal,

    #[display("integer literal")]
    Integer,

    #[display("identifier")]
    Ident,

    // Keywords
    #[display("`nil`")]
    Nil,

    #[display("`true`")]
    True,

    #[display("`false`")]
    False,

    #[display("`import`")]
    Import,

    #[display("`export`")]
    Export,

    #[display("`extern`")]
    Extern,

    #[display("`from`")]
    From,

    #[display("`inline`")]
    Inline,

    #[display("`test`")]
    Test,

    #[display("`mod`")]
    Mod,

    #[display("`fn`")]
    Fn,

    #[display("`const`")]
    Const,

    #[display("`type`")]
    Type,

    #[display("`struct`")]
    Struct,

    #[display("`enum`")]
    Enum,

    #[display("`let`")]
    Let,

    #[display("`if`")]
    If,

    #[display("`else`")]
    Else,

    #[display("`for`")]
    For,

    #[display("`match`")]
    Match,

    #[display("`return`")]
    Return,

    #[display("`assert`")]
    Assert,

    #[display("`raise`")]
    Raise,

    #[display("`debug`")]
    Debug,

    #[display("`is`")]
    Is,

    #[display("`as`")]
    As,

    #[display("`super`")]
    Super,

    #[display("`project`")]
    Project,

    // Grouping
    #[display("`(`")]
    OpenParen,

    #[display("`)`")]
    CloseParen,

    #[display("`{{`")]
    OpenBrace,

    #[display("`}}`")]
    CloseBrace,

    #[display("`[`")]
    OpenBracket,

    #[display("`]`")]
    CloseBracket,

    // Arithmetic operators
    #[display("`+`")]
    Plus,

    #[display("`-`")]
    Minus,

    #[display("`*`")]
    Star,

    #[display("`/`")]
    Slash,

    #[display("`%`")]
    Percent,

    // Comparison operators
    #[display("`==`")]
    Equals,

    #[display("`!=`")]
    NotEquals,

    #[display("`<`")]
    LessThan,

    #[display("`>`")]
    GreaterThan,

    #[display("`<=`")]
    LessThanEquals,

    #[display("`>=`")]
    GreaterThanEquals,

    // Logical operators
    #[display("`!`")]
    Not,

    #[display("`&&`")]
    And,

    #[display("`||`")]
    Or,

    // Bitwise operators
    #[display("`~`")]
    BitwiseNot,

    #[display("`&`")]
    BitwiseAnd,

    #[display("`|`")]
    BitwiseOr,

    #[display("`^`")]
    BitwiseXor,

    #[display("`<<`")]
    LeftArithmeticShift,

    #[display("`>>`")]
    RightArithmeticShift,

    #[display("`>>>`")]
    RightLogicalShift,

    // Punctuation
    #[display("`=`")]
    Assign,

    #[display("`.`")]
    Dot,

    #[display("`,`")]
    Comma,

    #[display("`:`")]
    Colon,

    #[display("`;`")]
    Semicolon,

    #[display("`->`")]
    Arrow,

    #[display("`=>`")]
    FatArrow,

    #[display("`::`")]
    PathSeparator,

    #[display("`::<`")]
    TurboFish,

    #[display("`..`")]
    Range,

    #[display("`...`")]
    Spread,

    #[display("`#`")]
    Pound,

    #[display("`?`")]
    Question,

    // AST
    #[display("document")]
    Document,

    #[display("module item")]
    ModuleItem,

    #[display("attribute")]
    Attribute,

    #[display("function item")]
    FunctionItem,

    #[display("function parameter")]
    FunctionParameter,

    #[display("constant item")]
    ConstantItem,

    #[display("type alias item")]
    TypeAliasItem,

    #[display("struct item")]
    StructItem,

    #[display("struct field")]
    StructField,

    #[display("enum item")]
    EnumItem,

    #[display("enum variant")]
    EnumVariant,

    #[display("enum variant fields")]
    EnumVariantFields,

    #[display("enum discriminant")]
    EnumDiscriminant,

    #[display("import item")]
    ImportItem,

    #[display("import path")]
    ImportPath,

    #[display("import path segment")]
    ImportPathSegment,

    #[display("generic parameters")]
    GenericParameters,

    #[display("generic arguments")]
    GenericArguments,

    #[display("literal type")]
    LiteralType,

    #[display("path type")]
    PathType,

    #[display("union type")]
    UnionType,

    #[display("group type")]
    GroupType,

    #[display("pair type")]
    PairType,

    #[display("list type")]
    ListType,

    #[display("list type item")]
    ListTypeItem,

    #[display("lambda type")]
    LambdaType,

    #[display("lambda parameter")]
    LambdaParameter,

    #[display("block")]
    Block,

    #[display("let statement")]
    LetStmt,

    #[display("expression statement")]
    ExprStmt,

    #[display("if statement")]
    IfStmt,

    #[display("return statement")]
    ReturnStmt,

    #[display("assert statement")]
    AssertStmt,

    #[display("raise statement")]
    RaiseStmt,

    #[display("debug statement")]
    DebugStmt,

    #[display("path expression")]
    PathExpr,

    #[display("path segment")]
    PathSegment,

    #[display("struct initializer expression")]
    StructInitializerExpr,

    #[display("struct initializer field")]
    StructInitializerField,

    #[display("struct initializer spread")]
    StructInitializerSpread,

    #[display("literal expression")]
    LiteralExpr,

    #[display("hole expression")]
    HoleExpr,

    #[display("const expression")]
    ConstExpr,

    #[display("group expression")]
    GroupExpr,

    #[display("pair expression")]
    PairExpr,

    #[display("list expression")]
    ListExpr,

    #[display("list item")]
    ListItem,

    #[display("prefix expression")]
    PrefixExpr,

    #[display("binary expression")]
    BinaryExpr,

    #[display("function call expression")]
    FunctionCallExpr,

    #[display("if expression")]
    IfExpr,

    #[display("for expression")]
    ForExpr,

    #[display("for clause")]
    ForClause,

    #[display("for filter")]
    ForFilter,

    #[display("for fold")]
    ForFold,

    #[display("match expression")]
    MatchExpr,

    #[display("match arm")]
    MatchArm,

    #[display("match arm condition")]
    MatchArmGuard,

    #[display("guard expression")]
    GuardExpr,

    #[display("cast expression")]
    CastExpr,

    #[display("field access expression")]
    FieldAccessExpr,

    #[display("index expression")]
    IndexExpr,

    #[display("slice expression")]
    SliceExpr,

    #[display("lambda expression")]
    LambdaExpr,

    #[display("named binding")]
    NamedBinding,

    #[display("pair binding")]
    PairBinding,

    #[display("list binding")]
    ListBinding,

    #[display("list binding item")]
    ListBindingItem,

    #[display("struct binding")]
    StructBinding,

    #[display("struct field binding")]
    StructFieldBinding,

    // Unexpected cases
    #[display("error")]
    Error,

    #[display("eof")]
    Eof,
}

#[macro_export]
macro_rules! T {
    [nil] => { $crate::SyntaxKind::Nil };
    [true] => { $crate::SyntaxKind::True };
    [false] => { $crate::SyntaxKind::False };
    [import] => { $crate::SyntaxKind::Import };
    [export] => { $crate::SyntaxKind::Export };
    [extern] => { $crate::SyntaxKind::Extern };
    [from] => { $crate::SyntaxKind::From };
    [inline] => { $crate::SyntaxKind::Inline };
    [test] => { $crate::SyntaxKind::Test };
    [mod] => { $crate::SyntaxKind::Mod };
    [fn] => { $crate::SyntaxKind::Fn };
    [const] => { $crate::SyntaxKind::Const };
    [type] => { $crate::SyntaxKind::Type };
    [struct] => { $crate::SyntaxKind::Struct };
    [enum] => { $crate::SyntaxKind::Enum };
    [let] => { $crate::SyntaxKind::Let };
    [if] => { $crate::SyntaxKind::If };
    [else] => { $crate::SyntaxKind::Else };
    [for] => { $crate::SyntaxKind::For };
    [match] => { $crate::SyntaxKind::Match };
    [return] => { $crate::SyntaxKind::Return };
    [assert] => { $crate::SyntaxKind::Assert };
    [raise] => { $crate::SyntaxKind::Raise };
    [debug] => { $crate::SyntaxKind::Debug };
    [is] => { $crate::SyntaxKind::Is };
    [as] => { $crate::SyntaxKind::As };
    [super] => { $crate::SyntaxKind::Super };
    [project] => { $crate::SyntaxKind::Project };
    ['('] => { $crate::SyntaxKind::OpenParen };
    [')'] => { $crate::SyntaxKind::CloseParen };
    ['{'] => { $crate::SyntaxKind::OpenBrace };
    ['}'] => { $crate::SyntaxKind::CloseBrace };
    ['['] => { $crate::SyntaxKind::OpenBracket };
    [']'] => { $crate::SyntaxKind::CloseBracket };
    [+] => { $crate::SyntaxKind::Plus };
    [-] => { $crate::SyntaxKind::Minus };
    [*] => { $crate::SyntaxKind::Star };
    [/] => { $crate::SyntaxKind::Slash };
    [%] => { $crate::SyntaxKind::Percent };
    [==] => { $crate::SyntaxKind::Equals };
    [!=] => { $crate::SyntaxKind::NotEquals };
    [<] => { $crate::SyntaxKind::LessThan };
    [>] => { $crate::SyntaxKind::GreaterThan };
    [<=] => { $crate::SyntaxKind::LessThanEquals };
    [>=] => { $crate::SyntaxKind::GreaterThanEquals };
    [!] => { $crate::SyntaxKind::Not };
    [&&] => { $crate::SyntaxKind::And };
    [||] => { $crate::SyntaxKind::Or };
    [&] => { $crate::SyntaxKind::BitwiseAnd };
    [|] => { $crate::SyntaxKind::BitwiseOr };
    [~] => { $crate::SyntaxKind::BitwiseNot };
    [^] => { $crate::SyntaxKind::BitwiseXor };
    [<<] => { $crate::SyntaxKind::LeftArithmeticShift };
    [>>] => { $crate::SyntaxKind::RightArithmeticShift };
    [>>>] => { $crate::SyntaxKind::RightLogicalShift };
    [=] => { $crate::SyntaxKind::Assign };
    [.] => { $crate::SyntaxKind::Dot };
    [,] => { $crate::SyntaxKind::Comma };
    [:] => { $crate::SyntaxKind::Colon };
    [;] => { $crate::SyntaxKind::Semicolon };
    [->] => { $crate::SyntaxKind::Arrow };
    [=>] => { $crate::SyntaxKind::FatArrow };
    [::] => { $crate::SyntaxKind::PathSeparator };
    [..] => { $crate::SyntaxKind::Range };
    [...] => { $crate::SyntaxKind::Spread };
    [#] => { $crate::SyntaxKind::Pound };
    [?] => { $crate::SyntaxKind::Question };
}

impl SyntaxKind {
    pub const LITERAL: &[Self] = &[
        SyntaxKind::String,
        SyntaxKind::Hex,
        SyntaxKind::Binary,
        SyntaxKind::Octal,
        SyntaxKind::Integer,
        T![nil],
        T![true],
        T![false],
        T![super],
    ];
    pub const INTEGER_LITERAL: &[Self] =
        &[SyntaxKind::Integer, SyntaxKind::Binary, SyntaxKind::Octal];
    pub const PREFIX_OPS: &[Self] = &[T![!], T![-], T![+], T![~]];
    pub const BINARY_OPS: &[Self] = &[
        T![+],
        T![-],
        T![*],
        T![/],
        T![%],
        T![<],
        T![>],
        T![<=],
        T![>=],
        T![==],
        T![!=],
        T![&&],
        T![||],
        T![&],
        T![|],
        T![^],
        T![>>>],
        T![<<],
        T![>>],
    ];

    pub const fn binary_binding_power(self) -> Option<(u8, u8)> {
        match self {
            T![||] => Some((1, 2)),
            T![&&] => Some((3, 4)),
            T![==] | T![!=] => Some((5, 6)),
            T![<] | T![>] | T![<=] | T![>=] => Some((7, 8)),
            T![|] => Some((9, 10)),
            T![^] => Some((11, 12)),
            T![&] => Some((13, 14)),
            T![<<] | T![>>] | T![>>>] => Some((15, 16)),
            T![+] | T![-] => Some((17, 18)),
            T![*] | T![/] | T![%] => Some((19, 20)),
            _ => None,
        }
    }

    pub fn is_trivia(&self) -> bool {
        matches!(
            self,
            Self::Whitespace | Self::LineComment | Self::BlockComment | Self::Error
        )
    }

    pub fn split(&self) -> &'static [Self] {
        match self {
            SyntaxKind::Whitespace => &[Self::Whitespace],
            SyntaxKind::LineComment => &[Self::LineComment],
            SyntaxKind::BlockComment => &[Self::BlockComment],
            SyntaxKind::String => &[Self::String],
            SyntaxKind::Hex => &[Self::Hex],
            SyntaxKind::Binary => &[Self::Binary],
            SyntaxKind::Octal => &[Self::Octal],
            SyntaxKind::Integer => &[Self::Integer],
            SyntaxKind::Ident => &[Self::Ident],
            T![nil] => &[T![nil]],
            T![true] => &[T![true]],
            T![false] => &[T![false]],
            T![import] => &[T![import]],
            T![export] => &[T![export]],
            T![extern] => &[T![extern]],
            T![from] => &[T![from]],
            T![inline] => &[T![inline]],
            T![test] => &[T![test]],
            T![mod] => &[T![mod]],
            T![fn] => &[T![fn]],
            T![const] => &[T![const]],
            T![type] => &[T![type]],
            T![struct] => &[T![struct]],
            T![enum] => &[T![enum]],
            T![let] => &[T![let]],
            T![if] => &[T![if]],
            T![else] => &[T![else]],
            T![for] => &[T![for]],
            T![match] => &[T![match]],
            T![return] => &[T![return]],
            T![assert] => &[T![assert]],
            T![raise] => &[T![raise]],
            T![debug] => &[T![debug]],
            T![is] => &[T![is]],
            T![as] => &[T![as]],
            T![super] => &[T![super]],
            T![project] => &[T![project]],
            T!['('] => &[T!['(']],
            T![')'] => &[T![')']],
            T!['{'] => &[T!['{']],
            T!['}'] => &[T!['}']],
            T!['['] => &[T!['[']],
            T![']'] => &[T![']']],
            T![+] => &[T![+]],
            T![-] => &[T![-]],
            T![*] => &[T![*]],
            T![/] => &[T![/]],
            T![%] => &[T![%]],
            T![==] => &[T![=], T![=]],
            T![!=] => &[T![!], T![=]],
            T![<] => &[T![<]],
            T![>] => &[T![>]],
            T![<=] => &[T![<], T![=]],
            T![>=] => &[T![>], T![=]],
            T![!] => &[T![!]],
            T![&&] => &[T![&], T![&]],
            T![||] => &[T![|], T![|]],
            T![~] => &[T![~]],
            T![&] => &[T![&]],
            T![|] => &[T![|]],
            T![^] => &[T![^]],
            T![<<] => &[T![<], T![<]],
            T![>>] => &[T![>], T![>]],
            T![>>>] => &[T![>], T![>], T![>]],
            T![=] => &[T![=]],
            T![.] => &[T![.]],
            T![,] => &[T![,]],
            T![:] => &[T![:]],
            T![;] => &[T![;]],
            T![->] => &[T![-], T![>]],
            T![=>] => &[T![=], T![>]],
            T![::] => &[T![:], T![:]],
            T![..] => &[T![.], T![.]],
            T![...] => &[T![.], T![.], T![.]],
            T![#] => &[T![#]],
            T![?] => &[T![?]],
            SyntaxKind::TurboFish => &[T![:], T![:], T![<]],
            SyntaxKind::Document => &[SyntaxKind::Document],
            SyntaxKind::ModuleItem => &[SyntaxKind::ModuleItem],
            SyntaxKind::Attribute => &[SyntaxKind::Attribute],
            SyntaxKind::FunctionItem => &[SyntaxKind::FunctionItem],
            SyntaxKind::FunctionParameter => &[SyntaxKind::FunctionParameter],
            SyntaxKind::ConstantItem => &[SyntaxKind::ConstantItem],
            SyntaxKind::TypeAliasItem => &[SyntaxKind::TypeAliasItem],
            SyntaxKind::StructItem => &[SyntaxKind::StructItem],
            SyntaxKind::StructField => &[SyntaxKind::StructField],
            SyntaxKind::EnumItem => &[SyntaxKind::EnumItem],
            SyntaxKind::EnumVariant => &[SyntaxKind::EnumVariant],
            SyntaxKind::EnumVariantFields => &[SyntaxKind::EnumVariantFields],
            SyntaxKind::EnumDiscriminant => &[SyntaxKind::EnumDiscriminant],
            SyntaxKind::ImportItem => &[SyntaxKind::ImportItem],
            SyntaxKind::ImportPath => &[SyntaxKind::ImportPath],
            SyntaxKind::ImportPathSegment => &[SyntaxKind::ImportPathSegment],
            SyntaxKind::GenericParameters => &[SyntaxKind::GenericParameters],
            SyntaxKind::GenericArguments => &[SyntaxKind::GenericArguments],
            SyntaxKind::LiteralType => &[SyntaxKind::LiteralType],
            SyntaxKind::PathType => &[SyntaxKind::PathType],
            SyntaxKind::UnionType => &[SyntaxKind::UnionType],
            SyntaxKind::GroupType => &[SyntaxKind::GroupType],
            SyntaxKind::PairType => &[SyntaxKind::PairType],
            SyntaxKind::ListType => &[SyntaxKind::ListType],
            SyntaxKind::ListTypeItem => &[SyntaxKind::ListTypeItem],
            SyntaxKind::LambdaType => &[SyntaxKind::LambdaType],
            SyntaxKind::LambdaParameter => &[SyntaxKind::LambdaParameter],
            SyntaxKind::Block => &[SyntaxKind::Block],
            SyntaxKind::LetStmt => &[SyntaxKind::LetStmt],
            SyntaxKind::ExprStmt => &[SyntaxKind::ExprStmt],
            SyntaxKind::IfStmt => &[SyntaxKind::IfStmt],
            SyntaxKind::ReturnStmt => &[SyntaxKind::ReturnStmt],
            SyntaxKind::AssertStmt => &[SyntaxKind::AssertStmt],
            SyntaxKind::RaiseStmt => &[SyntaxKind::RaiseStmt],
            SyntaxKind::DebugStmt => &[SyntaxKind::DebugStmt],
            SyntaxKind::PathExpr => &[SyntaxKind::PathExpr],
            SyntaxKind::PathSegment => &[SyntaxKind::PathSegment],
            SyntaxKind::StructInitializerExpr => &[SyntaxKind::StructInitializerExpr],
            SyntaxKind::StructInitializerField => &[SyntaxKind::StructInitializerField],
            SyntaxKind::StructInitializerSpread => &[SyntaxKind::StructInitializerSpread],
            SyntaxKind::LiteralExpr => &[SyntaxKind::LiteralExpr],
            SyntaxKind::HoleExpr => &[SyntaxKind::HoleExpr],
            SyntaxKind::ConstExpr => &[SyntaxKind::ConstExpr],
            SyntaxKind::GroupExpr => &[SyntaxKind::GroupExpr],
            SyntaxKind::PairExpr => &[SyntaxKind::PairExpr],
            SyntaxKind::ListExpr => &[SyntaxKind::ListExpr],
            SyntaxKind::ListItem => &[SyntaxKind::ListItem],
            SyntaxKind::PrefixExpr => &[SyntaxKind::PrefixExpr],
            SyntaxKind::BinaryExpr => &[SyntaxKind::BinaryExpr],
            SyntaxKind::FunctionCallExpr => &[SyntaxKind::FunctionCallExpr],
            SyntaxKind::IfExpr => &[SyntaxKind::IfExpr],
            SyntaxKind::ForExpr => &[SyntaxKind::ForExpr],
            SyntaxKind::ForClause => &[SyntaxKind::ForClause],
            SyntaxKind::ForFilter => &[SyntaxKind::ForFilter],
            SyntaxKind::ForFold => &[SyntaxKind::ForFold],
            SyntaxKind::MatchExpr => &[SyntaxKind::MatchExpr],
            SyntaxKind::MatchArm => &[SyntaxKind::MatchArm],
            SyntaxKind::MatchArmGuard => &[SyntaxKind::MatchArmGuard],
            SyntaxKind::GuardExpr => &[SyntaxKind::GuardExpr],
            SyntaxKind::CastExpr => &[SyntaxKind::CastExpr],
            SyntaxKind::FieldAccessExpr => &[SyntaxKind::FieldAccessExpr],
            SyntaxKind::IndexExpr => &[SyntaxKind::IndexExpr],
            SyntaxKind::SliceExpr => &[SyntaxKind::SliceExpr],
            SyntaxKind::LambdaExpr => &[SyntaxKind::LambdaExpr],
            SyntaxKind::NamedBinding => &[SyntaxKind::NamedBinding],
            SyntaxKind::PairBinding => &[SyntaxKind::PairBinding],
            SyntaxKind::ListBinding => &[SyntaxKind::ListBinding],
            SyntaxKind::ListBindingItem => &[SyntaxKind::ListBindingItem],
            SyntaxKind::StructBinding => &[SyntaxKind::StructBinding],
            SyntaxKind::StructFieldBinding => &[SyntaxKind::StructFieldBinding],
            SyntaxKind::Error => &[SyntaxKind::Error],
            SyntaxKind::Eof => &[SyntaxKind::Eof],
        }
    }
}

#[cfg(test)]
mod tests {
    use super::SyntaxKind;

    #[test]
    fn every_binary_operator_has_binding_power() {
        for operator in SyntaxKind::BINARY_OPS {
            assert!(operator.binary_binding_power().is_some());
        }
    }
}
