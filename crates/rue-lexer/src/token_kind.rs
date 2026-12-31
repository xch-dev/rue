#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TokenKind {
    Whitespace,
    LineComment,
    BlockComment { is_terminated: bool },

    // Literals
    String { is_terminated: bool },
    Binary { is_terminated: bool },
    Octal { is_terminated: bool },
    Hex { is_terminated: bool },
    Integer,
    Ident,

    // Keywords
    Nil,
    True,
    False,
    Import,
    Export,
    Extern,
    From,
    Inline,
    Test,
    Mod,
    Fn,
    Const,
    Type,
    Struct,
    Enum,
    Let,
    If,
    Else,
    For,
    Match,
    Return,
    Assert,
    Raise,
    Debug,
    Is,
    As,
    Super,
    Project,

    // Grouping
    OpenParen,
    CloseParen,
    OpenBrace,
    CloseBrace,
    OpenBracket,
    CloseBracket,

    // Arithmetic operators
    Plus,
    Minus,
    Star,
    Slash,
    Percent,

    // Comparison operators
    Equals,
    LessThan,
    GreaterThan,

    // Logical operators
    Not,
    And,
    Or,

    // Bitwise operators
    Tilde,
    Xor,

    // Punctuation
    Dot,
    Comma,
    Colon,
    Semicolon,
    Pound,
    Question,

    Unknown,
}
