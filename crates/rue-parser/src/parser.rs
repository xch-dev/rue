use std::{mem, ops::Range};

use indexmap::IndexSet;
use rowan::{Checkpoint, GreenNodeBuilder, Language};
use rue_diagnostic::{
    Applicability, Diagnostic, DiagnosticKind, DiagnosticSeverity, Edit, Source, SrcLoc, Suggestion,
};
use rue_lexer::{EscapeError, Token, TokenKind, check_string_escapes};

use crate::{RueLang, SyntaxKind, SyntaxNode, T, document};

/// The maximum number of levels that constructs (such as expressions) can be nested in the source.
/// The syntax tree is processed recursively by the later stages of compilation, so deeper nesting
/// could overflow the stack. This leaves room for a 2 MiB thread, such as the language server's,
/// in a release build. It only limits the syntax tree, so the depth can still grow later on, such
/// as when the body of an inline function is expanded at each call, which lowering limits
/// separately, or when generic types are substituted, which isn't limited yet.
pub const MAX_NESTING_DEPTH: usize = 256;

/// Reports the escape sequences in a string literal that can't be decoded.
fn check_escapes(source: &Source, span: Range<usize>, diagnostics: &mut Vec<Diagnostic>) {
    check_string_escapes(&source.text[span.clone()], |range, error| {
        let kind = match error {
            EscapeError::Unknown(c) => {
                DiagnosticKind::UnknownEscape(format!("\\{}", c.escape_debug()))
            }
            // The string is already reported as unterminated
            EscapeError::LoneBackslash => return,
            EscapeError::InvalidHex => DiagnosticKind::InvalidHexEscape,
            EscapeError::HexOutOfRange => DiagnosticKind::HexEscapeOutOfRange,
            EscapeError::InvalidUnicode => DiagnosticKind::InvalidUnicodeEscape,
            EscapeError::InvalidCodePoint => DiagnosticKind::InvalidUnicodeCodePoint,
        };

        diagnostics.push(Diagnostic::new(
            SrcLoc::new(
                source.clone(),
                span.start + range.start..span.start + range.end,
            ),
            kind,
            DiagnosticSeverity::Error,
        ));
    });
}

#[derive(Debug)]
struct ParseToken {
    span: Range<usize>,
    kind: SyntaxKind,
}

#[derive(Debug, Clone)]
pub struct ParseResult {
    pub diagnostics: Vec<Diagnostic>,
    pub node: SyntaxNode,
}

#[derive(Debug)]
pub struct Parser {
    source: Source,
    parse_tokens: Vec<ParseToken>,
    pos: usize,
    expected: IndexSet<String>,
    last_error_pos: Option<usize>,
    recovering: bool,
    depth: usize,
    too_deep: bool,
    /// How many expressions before the body of an `if`, `match` or `for` the parser is in (see
    /// `condition_expr`).
    pub(crate) header_depth: usize,
    diagnostics: Vec<Diagnostic>,
    builder: GreenNodeBuilder<'static>,
}

impl Parser {
    pub fn new(source: Source, tokens: Vec<Token>) -> Self {
        let mut parse_tokens = Vec::with_capacity(tokens.len());
        let mut diagnostics = Vec::new();

        // Unterminated strings and block comments extend to the end of the file, so any syntax
        // errors at the end of the file are caused by them and aren't worth reporting
        let mut unterminated_at_eof = false;

        for token in tokens {
            let kind = match token.kind {
                TokenKind::Whitespace => SyntaxKind::Whitespace,
                TokenKind::LineComment => SyntaxKind::LineComment,
                TokenKind::BlockComment { is_terminated } => {
                    if !is_terminated {
                        unterminated_at_eof = true;
                        diagnostics.push(Diagnostic::new(
                            SrcLoc::new(source.clone(), token.span.clone()),
                            DiagnosticKind::UnterminatedBlockComment,
                            DiagnosticSeverity::Error,
                        ));
                    }
                    SyntaxKind::BlockComment
                }
                TokenKind::String { is_terminated } => {
                    if !is_terminated {
                        unterminated_at_eof = true;
                        diagnostics.push(Diagnostic::new(
                            SrcLoc::new(source.clone(), token.span.clone()),
                            DiagnosticKind::UnterminatedString,
                            DiagnosticSeverity::Error,
                        ));
                    }
                    check_escapes(&source, token.span.clone(), &mut diagnostics);
                    SyntaxKind::String
                }
                TokenKind::Hex { is_terminated } => {
                    if !is_terminated {
                        diagnostics.push(Diagnostic::new(
                            SrcLoc::new(source.clone(), token.span.clone()),
                            DiagnosticKind::UnterminatedHex,
                            DiagnosticSeverity::Error,
                        ));
                    }
                    SyntaxKind::Hex
                }
                TokenKind::Binary { is_terminated } => {
                    if !is_terminated {
                        diagnostics.push(Diagnostic::new(
                            SrcLoc::new(source.clone(), token.span.clone()),
                            DiagnosticKind::UnterminatedBinary,
                            DiagnosticSeverity::Error,
                        ));
                    }
                    SyntaxKind::Binary
                }
                TokenKind::Octal { is_terminated } => {
                    if !is_terminated {
                        diagnostics.push(Diagnostic::new(
                            SrcLoc::new(source.clone(), token.span.clone()),
                            DiagnosticKind::UnterminatedOctal,
                            DiagnosticSeverity::Error,
                        ));
                    }
                    SyntaxKind::Octal
                }
                TokenKind::Integer => SyntaxKind::Integer,
                TokenKind::Ident => SyntaxKind::Ident,
                TokenKind::Nil => T![nil],
                TokenKind::True => T![true],
                TokenKind::False => T![false],
                TokenKind::Import => T![import],
                TokenKind::Export => T![export],
                TokenKind::Extern => T![extern],
                TokenKind::From => T![from],
                TokenKind::Inline => T![inline],
                TokenKind::Test => T![test],
                TokenKind::Mod => T![mod],
                TokenKind::Fn => T![fn],
                TokenKind::Const => T![const],
                TokenKind::Type => T![type],
                TokenKind::Struct => T![struct],
                TokenKind::Enum => T![enum],
                TokenKind::Let => T![let],
                TokenKind::If => T![if],
                TokenKind::For => T![for],
                TokenKind::Else => T![else],
                TokenKind::Match => T![match],
                TokenKind::Return => T![return],
                TokenKind::Assert => T![assert],
                TokenKind::Raise => T![raise],
                TokenKind::Debug => T![debug],
                TokenKind::Is => T![is],
                TokenKind::As => T![as],
                TokenKind::Super => T![super],
                TokenKind::Project => T![project],
                TokenKind::OpenParen => T!['('],
                TokenKind::CloseParen => T![')'],
                TokenKind::OpenBrace => T!['{'],
                TokenKind::CloseBrace => T!['}'],
                TokenKind::OpenBracket => T!['['],
                TokenKind::CloseBracket => T![']'],
                TokenKind::Plus => T![+],
                TokenKind::Minus => T![-],
                TokenKind::Star => T![*],
                TokenKind::Slash => T![/],
                TokenKind::Percent => T![%],
                TokenKind::Equals => T![=],
                TokenKind::LessThan => T![<],
                TokenKind::GreaterThan => T![>],
                TokenKind::Not => T![!],
                TokenKind::And => T![&],
                TokenKind::Or => T![|],
                TokenKind::Tilde => T![~],
                TokenKind::Xor => T![^],
                TokenKind::Dot => T![.],
                TokenKind::Comma => T![,],
                TokenKind::Colon => T![:],
                TokenKind::Semicolon => T![;],
                TokenKind::Pound => T![#],
                TokenKind::Question => T![?],
                TokenKind::Unknown => {
                    diagnostics.push(Diagnostic::new(
                        SrcLoc::new(source.clone(), token.span.clone()),
                        DiagnosticKind::UnknownToken(source.text[token.span.clone()].to_string()),
                        DiagnosticSeverity::Error,
                    ));
                    SyntaxKind::Error
                }
            };

            parse_tokens.push(ParseToken {
                span: token.span,
                kind,
            });
        }

        let last_error_pos = unterminated_at_eof.then_some(parse_tokens.len());

        Self {
            source,
            parse_tokens,
            pos: 0,
            expected: IndexSet::new(),
            last_error_pos,
            recovering: false,
            depth: 0,
            too_deep: false,
            header_depth: 0,
            diagnostics,
            builder: GreenNodeBuilder::new(),
        }
    }

    pub fn parse(mut self) -> ParseResult {
        document(&mut self);
        ParseResult {
            diagnostics: self.diagnostics,
            node: SyntaxNode::new_root(self.builder.finish()),
        }
    }

    #[cfg(test)]
    pub(crate) fn parse_raw(self) -> ParseResult {
        ParseResult {
            diagnostics: self.diagnostics,
            node: SyntaxNode::new_root(self.builder.finish()),
        }
    }

    pub(crate) fn checkpoint(&mut self) -> Checkpoint {
        self.eat_trivia();
        self.builder.checkpoint()
    }

    pub(crate) fn start_including_trivia(&mut self, kind: SyntaxKind) {
        self.builder.start_node(RueLang::kind_to_raw(kind));
    }

    pub(crate) fn start(&mut self, kind: SyntaxKind) {
        self.eat_trivia();
        self.builder.start_node(RueLang::kind_to_raw(kind));
    }

    pub(crate) fn start_at(&mut self, checkpoint: Checkpoint, kind: SyntaxKind) {
        self.builder
            .start_node_at(checkpoint, RueLang::kind_to_raw(kind));
    }

    pub(crate) fn finish(&mut self) {
        self.builder.finish_node();
    }

    /// Parses a construct that can contain itself (such as an expression), which is one level
    /// deeper than the construct it's in. Each level is roughly one node in the syntax tree, so
    /// for example an argument of a function call is two levels deeper than the call's callee:
    /// one for the call wrapping the callee, and one for the argument expression. If that's
    /// deeper than [`MAX_NESTING_DEPTH`], it isn't parsed and [`None`] is returned instead (see
    /// [`Self::deepen`]).
    pub(crate) fn nested<T>(&mut self, f: impl FnOnce(&mut Self) -> T) -> Option<T> {
        let depth = self.depth;
        let result = self.deepen().then(|| f(self));
        self.depth = depth;
        result
    }

    /// Adds a level of nesting until the end of the enclosing [`Self::nested`] call. This is for
    /// constructs that are parsed in a loop rather than recursively, but which still nest in the
    /// syntax tree, such as a chain of binary operators.
    ///
    /// Returns false if this is deeper than [`MAX_NESTING_DEPTH`]. In that case, an error is
    /// reported and parsing stops, since the rest of the file could nest even deeper. From then
    /// on the parser is at the end of the file, so every construct that's still open finishes
    /// without reporting any more errors, and [`Self::skip_rest`] adds the remaining tokens.
    pub(crate) fn deepen(&mut self) -> bool {
        if self.depth < MAX_NESTING_DEPTH {
            self.depth += 1;
            return true;
        }

        if !self.too_deep {
            self.eat_trivia();

            // This is reported even while recovering from an earlier error, since the rest of
            // the file is skipped and the error would otherwise never be reported
            self.recovering = false;
            self.last_error_pos = None;
            self.expected.clear();
            self.push_error(DiagnosticKind::NestingTooDeep(MAX_NESTING_DEPTH));

            self.too_deep = true;
        }

        false
    }

    /// Adds the tokens that were skipped after exceeding the nesting limit to the current node,
    /// so that the syntax tree still contains all of the source. This is done at the end of the
    /// file, so that they're in the root node rather than deep inside of the tree, where they
    /// would make the text of every node around them as long as the rest of the file.
    pub(crate) fn skip_rest(&mut self) {
        while let Some(token) = self.parse_tokens.get(self.pos) {
            let kind = if token.kind.is_trivia() {
                token.kind
            } else {
                SyntaxKind::Error
            };

            self.builder.token(
                RueLang::kind_to_raw(kind),
                &self.source.text[token.span.clone()],
            );

            self.pos += 1;
        }
    }

    /// The index of the current token, which can be compared to detect whether progress was made.
    pub(crate) fn pos(&mut self) -> usize {
        self.eat_trivia();
        self.pos
    }

    pub(crate) fn at_any(&mut self, kinds: &[SyntaxKind]) -> Option<SyntaxKind> {
        self.at_any_inner(kinds, true)
    }

    /// Like [`Self::at_any`], but doesn't add the kinds to the expected set for diagnostics.
    pub(crate) fn at_any_quiet(&mut self, kinds: &[SyntaxKind]) -> Option<SyntaxKind> {
        self.at_any_inner(kinds, false)
    }

    /// Prefers the longest match, so that for example `>>` is matched rather than `>`.
    fn at_any_inner(&mut self, kinds: &[SyntaxKind], record: bool) -> Option<SyntaxKind> {
        let mut found: Option<SyntaxKind> = None;

        for &kind in kinds {
            if self.at_inner(kind, record)
                && found.is_none_or(|found| kind.split().len() > found.split().len())
            {
                found = Some(kind);
            }
        }

        found
    }

    pub(crate) fn at(&mut self, kind: SyntaxKind) -> bool {
        self.at_inner(kind, true)
    }

    /// Like [`Self::at`], but doesn't add the kind to the expected set for diagnostics.
    pub(crate) fn at_quiet(&mut self, kind: SyntaxKind) -> bool {
        self.at_inner(kind, false)
    }

    fn at_inner(&mut self, kind: SyntaxKind, record: bool) -> bool {
        self.eat_trivia();

        if record {
            self.expected.insert(kind.to_string());
        }

        let split = kind.split();

        for (i, kind) in split.iter().enumerate() {
            if self.nth(i) != *kind {
                return false;
            }
        }

        true
    }

    /// Returns the kind of the `n`th non-trivia token after the current position.
    pub(crate) fn lookahead(&self, n: usize) -> SyntaxKind {
        self.upcoming()
            .nth(n)
            .map_or(SyntaxKind::Eof, |token| token.kind)
    }

    /// The non-trivia tokens from the current position on.
    fn upcoming(&self) -> impl Iterator<Item = &ParseToken> {
        self.parse_tokens[self.lookahead_start()..]
            .iter()
            .filter(|token| !token.kind.is_trivia())
    }

    /// Where the tokens that are looked ahead at start, which is the end once the nesting limit is
    /// exceeded, so that nothing more is parsed.
    fn lookahead_start(&self) -> usize {
        if self.too_deep {
            self.parse_tokens.len()
        } else {
            self.pos.min(self.parse_tokens.len())
        }
    }

    /// Whether the token is an identifier with the given text.
    fn is_word(&self, token: &ParseToken, word: &str) -> bool {
        token.kind == SyntaxKind::Ident && &self.source.text[token.span.clone()] == word
    }

    /// Whether the `n`th non-trivia token after the current position is an identifier with the
    /// given text (see [`Self::at_word`]). Unlike that, this doesn't add the word to the expected
    /// set for diagnostics.
    pub(crate) fn lookahead_word(&self, n: usize, word: &str) -> bool {
        self.upcoming()
            .nth(n)
            .is_some_and(|token| self.is_word(token, word))
    }

    /// Whether the current token is the first one on its line (ignoring trivia).
    pub(crate) fn at_line_start(&mut self) -> bool {
        self.eat_trivia();

        self.parse_tokens[..self.pos]
            .iter()
            .rev()
            .take_while(|token| token.kind.is_trivia())
            .any(|token| self.source.text[token.span.clone()].contains('\n'))
    }

    /// Returns the kind of the first non-trivia token after the delimited group (such as `{...}`)
    /// that starts at the current token, which is the end of the file if the group isn't closed.
    pub(crate) fn lookahead_past_group(&self) -> SyntaxKind {
        self.token_past_group()
            .map_or(SyntaxKind::Eof, |token| token.kind)
    }

    /// Whether the first non-trivia token after the delimited group that starts at the current
    /// token (see [`Self::lookahead_past_group`]) is the given token, or one of the given words,
    /// which are only keywords where they're expected (see [`Self::at_word`]).
    pub(crate) fn past_group_at(&self, kind: SyntaxKind, words: &[&str]) -> bool {
        self.token_past_group().is_some_and(|token| {
            token.kind == kind || words.iter().any(|word| self.is_word(token, word))
        })
    }

    /// The first non-trivia token after the delimited group that starts at the current token, if
    /// the group is closed and there's a token after it.
    fn token_past_group(&self) -> Option<&ParseToken> {
        self.parse_tokens[self.group_end()?..]
            .iter()
            .find(|token| !token.kind.is_trivia())
    }

    /// Where in the tokens the delimited group that starts at the current token ends, which is
    /// right after its closing token, if it's closed.
    fn group_end(&self) -> Option<usize> {
        let start = self.lookahead_start();
        let mut depth = 0usize;

        for (index, token) in self.parse_tokens.iter().enumerate().skip(start) {
            match token.kind {
                T!['('] | T!['['] | T!['{'] => depth += 1,
                T![')'] | T![']'] | T!['}'] => depth = depth.saturating_sub(1),
                kind if kind.is_trivia() => continue,
                _ => {}
            }

            if depth == 0 {
                return Some(index + 1);
            }
        }

        None
    }

    /// Whether the delimited group that starts at the current token is followed by the given token
    /// on the same line, like the body of an `if` after a struct initializer in its condition, as
    /// in `if value == Point {} {`.
    pub(crate) fn past_group_on_line_at(&self, kind: SyntaxKind) -> bool {
        let Some(end) = self.group_end() else {
            return false;
        };

        for token in &self.parse_tokens[end..] {
            if !token.kind.is_trivia() {
                return token.kind == kind;
            }

            if self.source.text[token.span.clone()].contains('\n') {
                return false;
            }
        }

        false
    }

    /// Where the next non-trivia token starts.
    pub(crate) fn next_start(&self) -> usize {
        self.upcoming()
            .next()
            .map_or(self.source.text.len(), |token| token.span.start)
    }

    /// Where the last non-trivia token that was parsed ends.
    pub(crate) fn previous_end(&self) -> usize {
        self.parse_tokens[..self.pos.min(self.parse_tokens.len())]
            .iter()
            .rev()
            .find(|token| !token.kind.is_trivia())
            .map_or(0, |token| token.span.end)
    }

    /// Reports that a struct initializer in the given range needs parentheses, since it's before
    /// the body of an `if`, `match` or `for`, with a suggestion that adds them.
    pub(crate) fn error_unparenthesized_struct_initializer(
        &mut self,
        span: Range<usize>,
        path_end: usize,
    ) {
        let path = self.source.text[span.start..path_end].to_string();
        let message = format!("Wrap it in parentheses: `({path} {{ ... }})`");
        let at = |offset: usize| SrcLoc::new(self.source.clone(), offset..offset);

        let mut diagnostic = Diagnostic::new(
            SrcLoc::new(self.source.clone(), span.clone()),
            DiagnosticKind::UnparenthesizedStructInitializer(path),
            DiagnosticSeverity::Error,
        );
        diagnostic.suggestions.push(Suggestion::new(
            message,
            vec![Edit::new(at(span.start), "("), Edit::new(at(span.end), ")")],
            Applicability::MachineApplicable,
        ));

        self.diagnostics.push(diagnostic);
    }

    pub(crate) fn try_eat(&mut self, kind: SyntaxKind) -> bool {
        if self.at(kind) {
            self.bump(kind);
            true
        } else {
            false
        }
    }

    /// Consumes the token if it's present, otherwise reports an error without consuming anything.
    /// This allows the caller to continue parsing as though the token was there, which prevents a
    /// single missing token from swallowing the next valid construct.
    pub(crate) fn expect(&mut self, kind: SyntaxKind) -> bool {
        if self.at(kind) {
            self.bump(kind);
            true
        } else {
            self.error_unexpected();
            false
        }
    }

    /// Whether the current token is an identifier with the given text, which is a word that's only
    /// a keyword where it's expected, such as `in` and `fold` in a `for` expression.
    pub(crate) fn at_word(&mut self, word: &str) -> bool {
        self.eat_trivia();
        self.expected.insert(format!("`{word}`"));

        self.nth(0) == SyntaxKind::Ident
            && self
                .parse_tokens
                .get(self.pos)
                .is_some_and(|token| self.is_word(token, word))
    }

    /// Consumes the word if it's present (see [`Self::at_word`]), and otherwise reports an error
    /// without consuming anything.
    pub(crate) fn expect_word(&mut self, word: &str) -> bool {
        if self.at_word(word) {
            self.bump(SyntaxKind::Ident);
            true
        } else {
            self.error_unexpected();
            false
        }
    }

    /// Adds a description of what was expected (such as "expression") to the set of expected
    /// items that will be included in the next diagnostic.
    pub(crate) fn expected(&mut self, name: &str) {
        self.expected.insert(name.to_string());
    }

    pub(crate) fn clear_expected(&mut self) {
        self.expected.clear();
    }

    fn nth(&self, n: usize) -> SyntaxKind {
        if self.too_deep {
            return SyntaxKind::Eof;
        }

        self.parse_tokens
            .get(self.pos + n)
            .map_or(SyntaxKind::Eof, |token| token.kind)
    }

    pub(crate) fn eat_trivia(&mut self) {
        while self.nth(0).is_trivia() {
            self.bump(self.nth(0));
        }
    }

    /// Reports an unexpected token error at the current token, listing what was expected.
    pub(crate) fn error_unexpected(&mut self) {
        self.eat_trivia();
        let expected = mem::take(&mut self.expected);
        let found = self.nth(0).to_string();
        self.push_error(DiagnosticKind::UnexpectedToken(
            found,
            expected.into_iter().collect(),
        ));
    }

    pub(crate) fn error(&mut self, kind: DiagnosticKind) {
        self.eat_trivia();
        self.expected.clear();
        self.push_error(kind);
    }

    /// After an error, any further errors are suppressed until a token has been successfully
    /// parsed, since they're almost always caused by the first error rather than being new
    /// mistakes. For the same reason, only one error is reported per token.
    fn push_error(&mut self, kind: DiagnosticKind) {
        if self.recovering || self.last_error_pos == Some(self.pos) {
            return;
        }

        self.recovering = true;
        self.last_error_pos = Some(self.pos);

        let len = self.source.text.len();

        let span = self
            .parse_tokens
            .get(self.pos)
            .map_or(len..len, |token| token.span.clone());

        self.diagnostics.push(Diagnostic::new(
            SrcLoc::new(self.source.clone(), span),
            kind,
            DiagnosticSeverity::Error,
        ));
    }

    /// Consumes the current token as an error token, so that it remains in the syntax tree. Does
    /// nothing at the end of the file, including after exceeding the nesting limit.
    pub(crate) fn bump_as_error(&mut self) {
        self.eat_trivia();

        if self.too_deep {
            return;
        }

        let Some(token) = self.parse_tokens.get(self.pos) else {
            return;
        };

        self.expected.clear();

        self.builder.token(
            RueLang::kind_to_raw(SyntaxKind::Error),
            &self.source.text[token.span.clone()],
        );

        self.pos += 1;
    }

    fn bump(&mut self, kind: SyntaxKind) {
        self.expected.clear();

        if !kind.is_trivia() {
            self.recovering = false;
        }

        let len = kind.split().len();

        let span =
            self.parse_tokens[self.pos].span.start..self.parse_tokens[self.pos + len - 1].span.end;

        self.builder
            .token(RueLang::kind_to_raw(kind), &self.source.text[span]);

        self.pos += len;
    }
}
