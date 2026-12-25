//! Plain-data queries over a compiled project, for command-line tools: the same hover text and
//! definitions the editor shows (see `lib.rs`'s handlers), but addressed by byte offset and
//! returned as plain data, so callers don't need the LSP types.

use std::path::Path;

use rowan::TextRange;
use rue_compiler::{Compiler, FileTree};
use rue_diagnostic::{LineCol, Source, SourceKind};
use rue_hir::Declaration;

use crate::cache::Cache;

pub use crate::cache::{Hovered, Role, hover_declaration};

/// A project's compile, answering queries about one of its files at a time, like the editor's
/// [`Cache`] but with offset-based, plain-data methods.
#[derive(Debug)]
pub struct Query {
    cache: Cache,
}

impl Query {
    pub fn new(ctx: Compiler, tree: FileTree, source: Source, entrypoint: &Path) -> Self {
        Self {
            cache: Cache::new(ctx, tree, source, entrypoint),
        }
    }

    /// Sets the file that queries are about.
    pub fn set_source(&mut self, source: Source) {
        self.cache.set_source(source);
    }

    /// The byte offset of a 1-based `line` and `col` (columns counted in characters) in the
    /// source, like an editor's position.
    pub fn offset(&self, line: usize, col: usize) -> usize {
        let source = self.cache.source();
        source.line_index_with_carriage_returns().offset(
            &source.text,
            LineCol {
                line: line - 1,
                col: col - 1,
            },
        )
    }

    /// The 1-based line and column of a byte offset in the source.
    pub fn line_col(&self, offset: usize) -> LineCol {
        self.cache.source().line_col(offset)
    }

    /// What's at the offset: each item's declaration and documentation, the same as hover.
    pub fn hover(&mut self, offset: usize) -> Vec<Hovered> {
        let scopes = self.cache.scopes(offset);
        self.cache.hover(&scopes, offset)
    }

    /// Where the item at the offset is defined (or, at a declaration, where it's referenced), as
    /// `(source, span, role)` pairs, the standard library included.
    pub fn definitions(&self, offset: usize) -> Vec<(SourceKind, TextRange, Role)> {
        self.cache.definition_spans(offset)
    }

    /// Every declaration with the given name in the sources the predicate accepts, as
    /// `(declaration, source, span)` — for looking a name up instead of a position.
    pub fn declarations_named(
        &self,
        name: &str,
        source: impl Fn(&SourceKind) -> bool,
    ) -> Vec<(Declaration, SourceKind, TextRange)> {
        self.cache.declarations_named(name, source)
    }

    /// The name of every declaration in the sources the predicate accepts, for suggestions.
    pub fn declaration_names(&self, source: impl Fn(&SourceKind) -> bool) -> Vec<String> {
        self.cache.declaration_names(source)
    }

    /// What a symbol is, such as a constant or a function.
    pub fn symbol(&self, symbol: rue_hir::SymbolId) -> &rue_hir::Symbol {
        self.cache.symbol(symbol)
    }

    /// The name of a type, as it's written in the source.
    pub fn type_name(&mut self, ty: rue_types::TypeId) -> String {
        self.cache.type_name_of(ty)
    }

    /// Compiles a symbol to the program that computes its value, like
    /// [`FileTree::compile_symbol`].
    pub fn compile_symbol(
        &mut self,
        allocator: &mut clvmr::Allocator,
        symbol: rue_hir::SymbolId,
        base_path: &Path,
    ) -> Result<rue_compiler::CompiledExport, rue_compiler::Error> {
        self.cache.compile_symbol(allocator, symbol, base_path)
    }

    /// The options the project is compiled with.
    pub fn options(&self) -> &rue_options::CompilerOptions {
        self.cache.options()
    }

    /// The source of a file, from the project's tree or the standard library.
    pub fn source_of(&self, kind: &SourceKind) -> Option<Source> {
        self.cache
            .tree()
            .find(kind)
            .map(|file| file.source.clone())
            .or_else(|| rue_compiler::std_source(kind))
    }

    /// Renders a `(source, span)` from [`Self::definitions`] as `<file>:<line>:<col>-<line>:<col>`
    /// (1-based, columns in characters), with the file shown relative to `base` when it's inside
    /// it.
    pub fn render_span(&self, kind: &SourceKind, span: TextRange, base: &Path) -> Option<String> {
        let source = self.source_of(kind)?;
        let start = source.line_col(span.start().into());
        let end = source.line_col(span.end().into());
        Some(format!("{}:{start}-{end}", kind.display(base)))
    }

    /// The items that the standard library exports, as `(name, declaration, source, span)`, for
    /// looking a standard-library name up.
    pub fn std_exports(&self) -> Vec<(String, Declaration, SourceKind, TextRange)> {
        self.cache.std_exports()
    }

    /// A builtin value or type with the name, as `(declarations, documentation)`, if it's one.
    pub fn builtin(&self, name: &str) -> Option<(Vec<String>, Option<String>)> {
        self.cache.builtin(name)
    }

    /// The names of the builtin values and types, for suggestions.
    pub fn builtin_names(&self) -> Vec<String> {
        self.cache.builtin_names()
    }

    /// The names a module exports, for documenting the module itself.
    pub fn module_exports(&self, module: rue_hir::SymbolId) -> Vec<String> {
        self.cache.module_exports(module)
    }

    /// Whether the item at the offset is a declaration or a reference.
    pub fn role_at(&self, offset: usize) -> Option<Role> {
        self.cache.role_at(offset)
    }

    /// Whether the name is the declaration's exact name, rather than a variant's short name.
    pub fn is_exact_name(&self, declaration: Declaration, name: &str) -> bool {
        self.cache.is_exact_name(declaration, name)
    }
}
