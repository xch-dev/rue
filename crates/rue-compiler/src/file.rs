use std::{
    collections::{HashMap, HashSet},
    fs, io,
    path::{Path, PathBuf},
    string::FromUtf8Error,
    sync::Arc,
};

use clvmr::{Allocator, NodePtr};
use id_arena::Arena;
use include_dir::{Dir, DirEntry, include_dir};
use indexmap::{IndexMap, IndexSet, indexset};
use rowan::{TextRange, TextSize};
use rue_ast::{AstDocument, AstNode};
use rue_diagnostic::{
    Diagnostic, DiagnosticKind, DiagnosticSeverity, Name, Source, SourceKind, SrcLoc,
};
use rue_hir::{
    Declaration, DependencyGraph, Environment, Item, Lowerer, MAX_LOWERING_DEPTH,
    ModuleDeclarations, ModuleSymbol, Namespace, Scope, ScopeId, Symbol, SymbolId,
    has_reachable_unresolved,
};
use rue_lexer::Lexer;
use rue_lir::CodegenOptions;
use rue_parser::Parser;
use thiserror::Error;

use crate::{
    Compiler, EncodeError, ImportCache, SyntaxItemKind, build_debug_metadata, check_recursion,
    clvm_target, compile_default_items, compile_symbol_items, compile_type_items,
    const_eval::evaluate_const_exprs, declare_module_items, declare_symbol_items,
    declare_type_items, entrypoint::entrypoint, recheck_contractive_types, resolve_imports,
    resolve_pending_defaults,
};

#[derive(Debug, Error)]
pub enum Error {
    #[error("IO error: {0}")]
    Io(#[from] io::Error),

    #[error("Codegen error: {0}")]
    Lir(#[from] rue_lir::Error),

    #[error("Source not found in compilation unit")]
    SourceNotFound(SourceKind),

    #[error("UTF-8 conversion error: {0}")]
    Utf8(#[from] FromUtf8Error),

    #[error("Cannot generate code while compilation errors are present")]
    CompilationFailed,

    #[error("Internal compiler error: unresolved code was reached without a compilation error")]
    UnresolvedCodegen,

    /// Code generation can't report diagnostics, since they've already been reported by then, so
    /// this carries a diagnostic along with its formatted message, so tools can read it
    /// structurally (such as `--format json`).
    #[error("{message}")]
    LoweringTooDeep {
        diagnostic: Box<Diagnostic>,
        /// The diagnostic formatted as a message, for displaying as an error.
        message: String,
    },

    #[error("Debug metadata error: {0}")]
    DebugMetadata(#[from] EncodeError),
}

#[derive(Debug, Clone)]
pub struct CompiledTest {
    pub name: Option<String>,
    pub path: SourceKind,
    pub symbol: SymbolId,
    pub ptr: NodePtr,
}

impl CompiledTest {
    /// Compiles the test again, along with its debug metadata sidecar (see
    /// [`crate::debug_metadata`]). The program is the same as it was without the sidecar.
    pub fn with_debug_metadata(
        &self,
        ctx: &mut Compiler,
        allocator: &mut Allocator,
        base_path: &Path,
    ) -> Result<(NodePtr, Vec<u8>), Error> {
        Ok(
            codegen(ctx, allocator, self.symbol, base_path.to_path_buf(), true)?
                .with_debug_metadata(),
        )
    }
}

#[derive(Debug, Clone)]
pub struct CompiledExport {
    pub name: String,
    pub symbol: SymbolId,
    pub ptr: NodePtr,
    /// The debug metadata sidecar of the program, if it was requested (see
    /// [`FileTree::exports_with_debug_metadata`]).
    pub debug_metadata: Option<Vec<u8>>,
}

#[derive(Debug, Clone)]
pub enum FileTree {
    File(File),
    Directory(Directory),
}

static STD_DIR: Dir<'_> = include_dir!("$CARGO_MANIFEST_DIR/src/std");

/// The source of a standard-library file, such as `std/tree_hash.rue`. The standard library is
/// compiled into every compiler but isn't part of any project's tree, so its sources are read
/// from here instead.
pub fn std_source(kind: &SourceKind) -> Option<Source> {
    let SourceKind::Std(path) = kind else {
        return None;
    };

    let file = STD_DIR.get_file(path)?;
    let text = String::from_utf8(file.contents().to_vec()).ok()?;
    Some(Source::new(Arc::from(text), kind.clone()))
}

impl FileTree {
    pub fn empty(ctx: &mut Compiler) -> Result<Self, Error> {
        Self::load_std_dir(ctx, "empty".to_string(), &[])
    }

    pub(crate) fn load_std(ctx: &mut Compiler) -> Result<Self, Error> {
        Self::load_std_dir(ctx, "std".to_string(), STD_DIR.entries())
    }

    fn load_std_dir<'a>(
        ctx: &mut Compiler,
        name: String,
        entries: &'a [DirEntry<'a>],
    ) -> Result<Self, Error> {
        let scope = ctx.alloc_child_scope();

        let module = ctx.alloc_symbol(Symbol::Module(ModuleSymbol {
            name: Some(Name::new(name.as_str(), None)),
            scope,
            parent: None,
            declarations: ModuleDeclarations::default(),
        }));

        let mut children = Vec::new();

        for entry in entries {
            children.extend(Self::try_load_std_entry(ctx, entry)?);
        }

        Ok(Self::Directory(Directory::new(ctx, name, module, children)))
    }

    fn try_load_std_entry<'a>(
        ctx: &mut Compiler,
        entry: &'a DirEntry<'a>,
    ) -> Result<Option<Self>, Error> {
        let file_name = entry
            .path()
            .file_name()
            .ok_or(io::Error::new(
                io::ErrorKind::InvalidFilename,
                "Missing file name",
            ))?
            .to_string_lossy()
            .to_string();

        if let Some(file) = entry.as_file() {
            #[allow(clippy::case_sensitive_file_extension_comparisons)]
            if !file_name.ends_with(".rue") {
                return Ok(None);
            }

            let source_kind = SourceKind::Std(entry.path().to_string_lossy().to_string());

            let text = String::from_utf8(file.contents().to_vec())?;

            let source = Source::new(Arc::from(text), source_kind);

            Ok(Some(Self::File(File::new(
                ctx,
                file_name.replace(".rue", ""),
                source,
            ))))
        } else {
            Ok(Some(Self::load_std_dir(ctx, file_name, entry.children())?))
        }
    }

    pub fn compile_file(ctx: &mut Compiler, path: &Path) -> Result<Self, Error> {
        let tree = Self::File(File::new(
            ctx,
            "main".to_string(),
            Source::new(Arc::from(fs::read_to_string(path)?), normalize_path(path)?),
        ));

        tree.compile(ctx);

        Ok(tree)
    }

    pub fn compile_path(
        ctx: &mut Compiler,
        path: &Path,
        cache: &mut HashMap<SourceKind, String>,
    ) -> Result<Self, Error> {
        let tree = Self::load_path(ctx, path, cache)?;

        tree.compile(ctx);

        Ok(tree)
    }

    /// Reads and parses the files of a project, without compiling them. The text of a file in the
    /// cache is used instead of what's on disk.
    pub fn load_path(
        ctx: &mut Compiler,
        path: &Path,
        cache: &mut HashMap<SourceKind, String>,
    ) -> Result<Self, Error> {
        Self::load_path_with_directory_links(ctx, path, cache, |_| {})
    }

    /// Like [`Self::load_path`], calling `visit` for each directory symlink. Also reports a
    /// dangling link before returning the error, so a watcher can detect its target reappearing.
    pub fn load_path_with_directory_links(
        ctx: &mut Compiler,
        path: &Path,
        cache: &mut HashMap<SourceKind, String>,
        mut visit: impl FnMut(&Path),
    ) -> Result<Self, Error> {
        Ok(Self::try_from_path(ctx, path, cache, &mut visit)?
            .ok_or(io::Error::other("Invalid file extension"))?)
    }

    fn try_from_path(
        ctx: &mut Compiler,
        path: &Path,
        cache: &mut HashMap<SourceKind, String>,
        visit: &mut impl FnMut(&Path),
    ) -> Result<Option<Self>, Error> {
        let file_name = path
            .file_name()
            .ok_or(io::Error::new(
                io::ErrorKind::InvalidFilename,
                "Missing file name",
            ))?
            .to_string_lossy()
            .to_string();

        let metadata = fs::symlink_metadata(path)?;
        let metadata = if metadata.is_symlink() {
            let target = fs::metadata(path);
            if !target.as_ref().is_ok_and(fs::Metadata::is_file) {
                visit(path);
            }
            target?
        } else {
            metadata
        };

        if metadata.is_file() {
            if !file_name.ends_with(".rue") {
                return Ok(None);
            }

            let source_kind = normalize_path(path)?;

            let text = if let Some(text) = cache.get(&source_kind) {
                text.clone()
            } else {
                fs::read_to_string(path)?
            };

            let source = Source::new(Arc::from(text), source_kind);

            Ok(Some(Self::File(File::new(
                ctx,
                file_name.replace(".rue", ""),
                source,
            ))))
        } else {
            let scope = ctx.alloc_child_scope();

            let module = ctx.alloc_symbol(Symbol::Module(ModuleSymbol {
                name: Some(Name::new(file_name.as_str(), None)),
                scope,
                parent: None,
                declarations: ModuleDeclarations::default(),
            }));

            let mut children = Vec::new();

            // The order that a directory's entries are listed in depends on the file system, so
            // they're sorted to compile them (and report their diagnostics) in the same order
            let mut paths = fs::read_dir(path)?
                .map(|entry| entry.map(|entry| entry.path()))
                .collect::<Result<Vec<_>, _>>()?;

            paths.sort();

            for path in paths {
                let tree = Self::try_from_path(ctx, &path, cache, visit)?;
                children.extend(tree);
            }

            Ok(Some(Self::Directory(Directory::new(
                ctx, file_name, module, children,
            ))))
        }
    }

    pub fn name(&self) -> &str {
        match self {
            Self::File(file) => &file.name,
            Self::Directory(directory) => &directory.name,
        }
    }

    pub fn module(&self) -> SymbolId {
        match self {
            Self::File(file) => file.module,
            Self::Directory(directory) => directory.module,
        }
    }

    pub fn all_modules(&self) -> IndexSet<SymbolId> {
        match self {
            Self::File(file) => indexset![file.module],
            Self::Directory(directory) => directory
                .children
                .iter()
                .flat_map(Self::all_modules)
                .collect(),
        }
    }

    pub fn all_files(&self) -> Vec<&File> {
        match self {
            Self::File(file) => vec![file],
            Self::Directory(directory) => directory
                .children
                .iter()
                .flat_map(Self::all_files)
                .collect(),
        }
    }

    /// Compiles every file in the tree, and runs lints.
    ///
    /// If the compiler's [`Cancel`](crate::Cancel) (see [`Compiler::set_cancel`]) says to stop,
    /// the compile stops between phases or before the next item's body, and
    /// [`Compiler::is_cancelled`] is true afterwards. Nearly all of the time is spent compiling
    /// bodies, so it doesn't have to wait long. A compile that stopped is incomplete.
    pub fn compile(&self, ctx: &mut Compiler) {
        self.compile_impl(ctx, true);
    }

    /// Compiles every file in the tree. If `lint` is false (such as for the standard library),
    /// recursion isn't checked and lints aren't run.
    pub(crate) fn compile_impl(&self, ctx: &mut Compiler, lint: bool) {
        let mut cache = ImportCache::default();

        let modules = self.all_modules().into_iter().collect::<Vec<_>>();

        self.declare_modules(ctx);
        self.declare_types(ctx);

        // Every name that a module declares is in its scope by now (functions and constants are
        // only filled in later), so the imports can be resolved before the signatures that use
        // the types they import, and nothing that's declared later can change what they bind.
        resolve_imports(ctx, modules.clone(), &mut cache, false);

        self.declare_symbols(ctx);

        resolve_imports(ctx, modules, &mut cache, true);

        if ctx.is_cancelled() {
            return;
        }

        self.compile_types(ctx);
        recheck_contractive_types(ctx);
        self.compile_defaults(ctx);
        resolve_pending_defaults(ctx);
        self.compile_symbols(ctx);

        if ctx.is_cancelled() {
            return;
        }

        // A function that's used as a value is lowered as the constant whose value is its
        // program, which const expressions can already do
        ctx.add_program_constants();
        evaluate_const_exprs(ctx);

        if ctx.is_cancelled() {
            return;
        }

        if lint {
            check_recursion(ctx);

            let entrypoints = self.entrypoints(ctx);
            let solution_entrypoints = self.solution_entrypoints(ctx);
            let documents = self
                .all_files()
                .into_iter()
                .map(|file| (&file.source, &file.document))
                .collect();

            ctx.run_lints(documents, &entrypoints, &solution_entrypoints);
        } else {
            ctx.discard_lint_sites();
        }
    }

    /// The kind of the main file of the tree: the file itself for a single file, or `main.rue` at
    /// the top of a project's entrypoint directory, if there is one. The main file's exports are
    /// entrypoints alongside every file's `main`; an export of another file is an entrypoint
    /// when the main file re-exports it (see [`solution_entrypoints`](Self::solution_entrypoints)).
    pub fn main_file_kind(&self) -> Option<SourceKind> {
        match self {
            Self::File(file) => Some(file.source.kind.clone()),
            Self::Directory(directory) => directory.children.iter().find_map(|child| match child {
                // By the file's own name, not its path: a symlink is judged by the name it was
                // loaded under, like #647's `main_file()`
                Self::File(file) if file.name == "main" => Some(file.source.kind.clone()),
                _ => None,
            }),
        }
    }

    /// The functions whose parameters the solution provides: every file's `main` (each file can
    /// be built on its own, `rue build puzzles/vault.rue`, and `rue build --all` builds them
    /// all), and the main file's exports, with re-exports resolved to the declaration they name
    /// (a scope binds an imported name to the underlying symbol, so a re-exported function
    /// appears here as the function itself, whatever file its body is in). Unlike
    /// [`entrypoints`](Self::entrypoints), which lists everything live for the unused lints,
    /// this is what a built program's arguments bind to. Exported constants are included as
    /// their symbols; the passes that need the function follow the constant's value.
    pub fn solution_entrypoints(&self, ctx: &Compiler) -> HashSet<SymbolId> {
        let mut entrypoints = HashSet::new();
        // Every file's `main` can be built (`rue build puzzles/vault.rue`, `rue build --all`)
        for file in self.all_files() {
            if let Some(main) = ctx.scope(file.module(ctx).scope).symbol("main") {
                entrypoints.insert(main);
            }
        }
        if let Some(file) = self.main_file_kind().and_then(|kind| self.find(&kind)) {
            for (_, item) in ctx
                .scope(file.module(ctx).scope)
                .exported_items(Namespace::Value)
            {
                if let Item::Value(symbol) = item {
                    entrypoints.insert(symbol);
                }
            }
        }
        entrypoints
    }

    pub fn entrypoints(&self, ctx: &Compiler) -> HashSet<Declaration> {
        let mut entrypoints = ctx
            .tests()
            .map(|test| Declaration::Symbol(test.symbol))
            .collect::<HashSet<_>>();

        let mut stack = vec![self];

        while let Some(current) = stack.pop() {
            match current {
                Self::File(file) => {
                    let scope = file.module(ctx).scope;

                    if let Some(main) = ctx.scope(scope).symbol("main") {
                        entrypoints.insert(Declaration::Symbol(main));
                    }

                    for namespace in Namespace::ALL {
                        for (_, item) in ctx.scope(scope).exported_items(namespace) {
                            entrypoints.insert(item.into());

                            // A name that's ambiguous is exported along with everything it could
                            // refer to, whichever glob import bound it
                            let import = ctx.scope(scope).item_import(item);
                            entrypoints.extend(ctx.ambiguous_alternatives(import, item.into()));
                        }
                    }
                }
                Self::Directory(directory) => {
                    directory.children.iter().for_each(|child| {
                        stack.push(child);
                    });
                }
            }
        }

        entrypoints
    }

    pub fn main(
        &self,
        ctx: &mut Compiler,
        allocator: &mut Allocator,
        path: &SourceKind,
        base_path: PathBuf,
    ) -> Result<Option<NodePtr>, Error> {
        Ok(self
            .main_impl(ctx, allocator, path, base_path, false)?
            .map(|program| program.ptr))
    }

    /// Compiles `main` like [`main`](Self::main), along with its debug metadata sidecar (see
    /// [`crate::debug_metadata`]). The program is the same as it would be without the sidecar.
    pub fn main_with_debug_metadata(
        &self,
        ctx: &mut Compiler,
        allocator: &mut Allocator,
        path: &SourceKind,
        base_path: PathBuf,
    ) -> Result<Option<(NodePtr, Vec<u8>)>, Error> {
        Ok(self
            .main_impl(ctx, allocator, path, base_path, true)?
            .map(Generated::with_debug_metadata))
    }

    fn main_impl(
        &self,
        ctx: &mut Compiler,
        allocator: &mut Allocator,
        path: &SourceKind,
        base_path: PathBuf,
        debug_metadata: bool,
    ) -> Result<Option<Generated>, Error> {
        let tree = self
            .find(path)
            .ok_or_else(|| Error::SourceNotFound(path.clone()))?;

        let scope = ctx.module(tree.module).scope;
        let Some(main) = ctx.scope(scope).symbol("main") else {
            return Ok(None);
        };

        Ok(Some(codegen(
            ctx,
            allocator,
            main,
            base_path,
            debug_metadata,
        )?))
    }

    pub fn exports(
        &self,
        ctx: &mut Compiler,
        allocator: &mut Allocator,
        path: Option<&SourceKind>,
        export_name: Option<&str>,
        base_path: &Path,
    ) -> Result<Vec<CompiledExport>, Error> {
        self.exports_impl(ctx, allocator, path, export_name, base_path, false)
    }

    /// Compiles the exports like [`exports`](Self::exports), along with the debug metadata
    /// sidecar of each (see [`crate::debug_metadata`]). The programs are the same as they would
    /// be without the sidecars.
    pub fn exports_with_debug_metadata(
        &self,
        ctx: &mut Compiler,
        allocator: &mut Allocator,
        path: Option<&SourceKind>,
        export_name: Option<&str>,
        base_path: &Path,
    ) -> Result<Vec<CompiledExport>, Error> {
        self.exports_impl(ctx, allocator, path, export_name, base_path, true)
    }

    fn exports_impl(
        &self,
        ctx: &mut Compiler,
        allocator: &mut Allocator,
        path: Option<&SourceKind>,
        export_name: Option<&str>,
        base_path: &Path,
        debug_metadata: bool,
    ) -> Result<Vec<CompiledExport>, Error> {
        let Some(path) = path else {
            return Ok(self
                .all_files()
                .iter()
                .map(|file| {
                    self.exports_impl(
                        ctx,
                        allocator,
                        Some(&file.source.kind),
                        export_name,
                        base_path,
                        debug_metadata,
                    )
                })
                .collect::<Result<Vec<_>, Error>>()?
                .into_iter()
                .flatten()
                .collect());
        };

        let tree = self
            .find(path)
            .ok_or_else(|| Error::SourceNotFound(path.clone()))?;

        let scope = ctx.module(tree.module).scope;

        let mut exports = Vec::new();

        for (name, symbol) in ctx
            .scope(scope)
            .exported_symbols()
            .map(|(name, symbol)| (name.to_string(), symbol))
            .collect::<Vec<_>>()
        {
            if let Some(export_name) = export_name
                && name != export_name
            {
                continue;
            }

            let program = codegen(
                ctx,
                allocator,
                symbol,
                base_path.to_path_buf(),
                debug_metadata,
            )?;
            exports.push(CompiledExport {
                name,
                symbol,
                ptr: program.ptr,
                debug_metadata: program.debug_metadata,
            });
        }

        Ok(exports)
    }

    /// Compiles one symbol to the program that computes its value — for example a constant whose
    /// value `rue eval` prints — whether or not it's exported.
    pub fn compile_symbol(
        &self,
        ctx: &mut Compiler,
        allocator: &mut Allocator,
        symbol: SymbolId,
        base_path: &Path,
    ) -> Result<CompiledExport, Error> {
        let program = codegen(ctx, allocator, symbol, base_path.to_path_buf(), false)?;

        Ok(CompiledExport {
            name: ctx
                .symbol(symbol)
                .name()
                .map_or_else(String::new, |name| name.text().to_string()),
            symbol,
            ptr: program.ptr,
            debug_metadata: program.debug_metadata,
        })
    }

    pub fn tests(
        &self,
        ctx: &mut Compiler,
        allocator: &mut Allocator,
        path: Option<&SourceKind>,
        search_term: Option<&str>,
        base_path: &Path,
        std: bool,
    ) -> Result<Vec<CompiledTest>, Error> {
        let tests = ctx
            .tests()
            .filter(|test| {
                if let Some(path) = path
                    && &test.path != path
                {
                    return false;
                }

                if matches!(test.path, SourceKind::Std(_)) && !std {
                    return false;
                }

                if let Some(search_term) = search_term {
                    let Some(name) = &test.name else {
                        return false;
                    };

                    return name.to_lowercase().contains(&search_term.to_lowercase());
                }

                true
            })
            .cloned()
            .collect::<Vec<_>>();

        let mut outputs = Vec::new();

        for test in tests {
            let ptr = codegen(ctx, allocator, test.symbol, base_path.to_path_buf(), false)?.ptr;
            outputs.push(CompiledTest {
                name: test.name,
                path: test.path,
                symbol: test.symbol,
                ptr,
            });
        }

        Ok(outputs)
    }

    pub fn find(&self, path: &SourceKind) -> Option<&File> {
        match self {
            Self::File(file) => {
                if file.source.kind == *path {
                    Some(file)
                } else {
                    None
                }
            }
            Self::Directory(directory) => {
                directory.children.iter().find_map(|child| child.find(path))
            }
        }
    }

    fn declare_modules(&self, ctx: &mut Compiler) {
        match self {
            Self::File(file) => file.declare_modules(ctx),
            Self::Directory(directory) => directory.declare_modules(ctx),
        }
    }

    fn declare_types(&self, ctx: &mut Compiler) {
        match self {
            Self::File(file) => file.declare_types(ctx),
            Self::Directory(directory) => directory.declare_types(ctx),
        }
    }

    fn declare_symbols(&self, ctx: &mut Compiler) {
        match self {
            Self::File(file) => file.declare_symbols(ctx),
            Self::Directory(directory) => directory.declare_symbols(ctx),
        }
    }

    fn compile_types(&self, ctx: &mut Compiler) {
        match self {
            Self::File(file) => file.compile_types(ctx),
            Self::Directory(directory) => directory.compile_types(ctx),
        }
    }

    fn compile_defaults(&self, ctx: &mut Compiler) {
        match self {
            Self::File(file) => file.compile_defaults(ctx),
            Self::Directory(directory) => directory.compile_defaults(ctx),
        }
    }

    fn compile_symbols(&self, ctx: &mut Compiler) {
        match self {
            Self::File(file) => file.compile_symbols(ctx),
            Self::Directory(directory) => directory.compile_symbols(ctx),
        }
    }
}

#[derive(Debug, Clone)]
pub struct File {
    pub name: String,
    pub source: Source,
    pub document: AstDocument,
    pub module: SymbolId,
    pub sibling_scope: ScopeId,
}

impl File {
    pub fn new(ctx: &mut Compiler, name: String, source: Source) -> Self {
        let tokens = Lexer::new(&source.text).collect::<Vec<_>>();
        let parser = Parser::new(source.clone(), tokens);
        let parse_result = parser.parse();

        ctx.extend_diagnostics(parse_result.diagnostics);

        let document = AstDocument::cast(parse_result.node).unwrap();

        let sibling_scope = ctx.alloc_child_scope();
        let scope = ctx.alloc_scope(Scope::new(Some(sibling_scope)));
        ctx.add_sibling_scope(scope, sibling_scope);

        let module = ctx.alloc_symbol(Symbol::Module(ModuleSymbol {
            name: Some(Name::new(name.as_str(), None)),
            scope,
            parent: None,
            declarations: ModuleDeclarations::default(),
        }));

        ctx.add_syntax_for_source(
            SyntaxItemKind::FileModule(module),
            document.syntax().text_range(),
            source.kind.clone(),
        );

        Self {
            name,
            source,
            document,
            module,
            sibling_scope,
        }
    }

    pub(crate) fn module<'a>(&'a self, ctx: &'a Compiler) -> &'a ModuleSymbol {
        match ctx.symbol(self.module) {
            Symbol::Module(module) => module,
            _ => unreachable!(),
        }
    }

    fn module_mut<'a>(&'a self, ctx: &'a mut Compiler) -> &'a mut ModuleSymbol {
        match ctx.symbol_mut(self.module) {
            Symbol::Module(module) => module,
            _ => unreachable!(),
        }
    }

    fn begin(&self, ctx: &mut Compiler) -> ModuleDeclarations {
        let scope = self.module(ctx).scope;
        ctx.set_source(self.source.clone());
        ctx.push_scope(
            self.sibling_scope,
            self.document.syntax().text_range().start(),
        );
        ctx.push_scope(scope, self.document.syntax().text_range().start());

        let outer_scope = ctx
            .scope(self.sibling_scope)
            .parent()
            .expect("a file's sibling scope is in another scope");
        ctx.enter_file(self.module, outer_scope);

        self.module(ctx).declarations.clone()
    }

    fn end(&self, ctx: &mut Compiler, declarations: ModuleDeclarations) {
        ctx.exit_file();
        ctx.pop_scope(self.document.syntax().text_range().end());
        ctx.pop_scope(self.document.syntax().text_range().end());
        self.module_mut(ctx).declarations = declarations;
    }

    fn declare_modules(&self, ctx: &mut Compiler) {
        let mut declarations = self.begin(ctx);
        declare_module_items(ctx, self.document.items(), &mut declarations);
        self.end(ctx, declarations);
    }

    fn declare_types(&self, ctx: &mut Compiler) {
        let mut declarations = self.begin(ctx);
        declare_type_items(ctx, self.document.items(), &mut declarations);
        self.end(ctx, declarations);
    }

    fn declare_symbols(&self, ctx: &mut Compiler) {
        let declarations = self.begin(ctx);
        declare_symbol_items(ctx, self.document.items(), &declarations);
        self.end(ctx, declarations);
    }

    fn compile_types(&self, ctx: &mut Compiler) {
        let declarations = self.begin(ctx);
        compile_type_items(ctx, self.document.items(), &declarations);
        self.end(ctx, declarations);
    }

    fn compile_defaults(&self, ctx: &mut Compiler) {
        let declarations = self.begin(ctx);
        compile_default_items(ctx, self.document.items(), &declarations);
        self.end(ctx, declarations);
    }

    fn compile_symbols(&self, ctx: &mut Compiler) {
        let declarations = self.begin(ctx);
        compile_symbol_items(ctx, self.document.items(), &declarations);
        self.end(ctx, declarations);

        for scope in ctx.scope_stack().into_iter().rev() {
            ctx.add_syntax(
                SyntaxItemKind::Scope(scope),
                TextRange::new(
                    TextSize::from(0),
                    TextSize::from(self.source.text.len() as u32),
                ),
            );
        }
    }
}

#[derive(Debug, Clone)]
pub struct Directory {
    pub name: String,
    pub children: Vec<FileTree>,
    pub module: SymbolId,
}

impl Directory {
    pub fn new(
        ctx: &mut Compiler,
        name: String,
        module: SymbolId,
        children: Vec<FileTree>,
    ) -> Self {
        let scope = ctx.module(module).scope;

        let mut child_modules = IndexMap::new();

        for child in &children {
            let name = child.name().to_string();
            let module = child.module();
            child_modules.insert(name.clone(), module);
            ctx.scope_mut(scope).insert_module(name, module, true);
        }

        for child in &children {
            let mut child_modules = child_modules.clone();

            child_modules.shift_remove(child.name());

            for (name, module) in child_modules {
                if let FileTree::File(file) = child {
                    ctx.scope_mut(file.sibling_scope)
                        .insert_module(name, module, false);
                }
            }
        }

        Self {
            name,
            children,
            module,
        }
    }

    fn begin(&self, ctx: &mut Compiler) {
        ctx.push_module(self.module);
    }

    #[allow(clippy::unused_self)]
    fn end(&self, ctx: &mut Compiler) {
        ctx.pop_module();
    }

    fn declare_modules(&self, ctx: &mut Compiler) {
        self.begin(ctx);
        for child in &self.children {
            child.declare_modules(ctx);
        }
        self.end(ctx);
    }

    fn declare_types(&self, ctx: &mut Compiler) {
        self.begin(ctx);
        for child in &self.children {
            child.declare_types(ctx);
        }
        self.end(ctx);
    }

    fn declare_symbols(&self, ctx: &mut Compiler) {
        self.begin(ctx);
        for child in &self.children {
            child.declare_symbols(ctx);
        }
        self.end(ctx);
    }

    fn compile_types(&self, ctx: &mut Compiler) {
        self.begin(ctx);
        for child in &self.children {
            child.compile_types(ctx);
        }
        self.end(ctx);
    }

    fn compile_defaults(&self, ctx: &mut Compiler) {
        self.begin(ctx);
        for child in &self.children {
            child.compile_defaults(ctx);
        }
        self.end(ctx);
    }

    fn compile_symbols(&self, ctx: &mut Compiler) {
        self.begin(ctx);
        for child in &self.children {
            child.compile_symbols(ctx);
        }
        self.end(ctx);
    }
}

pub fn normalize_path(path: &Path) -> Result<SourceKind, Error> {
    Ok(SourceKind::File(
        path.canonicalize()?.to_string_lossy().to_string(),
    ))
}

/// Whether code for the symbol would rely on a placeholder for code that couldn't be compiled,
/// which is only expected when there are errors. A placeholder type is assignable to and from
/// every type, so any placeholder counts, even if no placeholder value is reachable from the
/// symbol.
pub(crate) fn has_uncovered_placeholder(ctx: &Compiler, symbol: SymbolId) -> bool {
    ctx.first_placeholder().is_some() || has_reachable_unresolved(ctx, symbol)
}

/// The code generated for a symbol.
struct Generated {
    ptr: NodePtr,
    /// The debug metadata sidecar of the code, if it was requested.
    debug_metadata: Option<Vec<u8>>,
}

impl Generated {
    /// The code and its debug metadata sidecar, which was requested.
    fn with_debug_metadata(self) -> (NodePtr, Vec<u8>) {
        let metadata = self.debug_metadata.expect("debug metadata was requested");
        (self.ptr, metadata)
    }
}

/// Generates the code for the symbol, along with its debug metadata sidecar if it's requested. The
/// sidecar is built from what's recorded along the way, which doesn't change the code.
fn codegen(
    ctx: &mut Compiler,
    allocator: &mut Allocator,
    symbol: SymbolId,
    base_path: PathBuf,
    debug_metadata: bool,
) -> Result<Generated, Error> {
    if ctx.has_errors() {
        return Err(Error::CompilationFailed);
    }

    let options = *ctx.options();

    // Unresolved code should always be accompanied by an error, but if it's not, refuse to
    // generate code rather than panicking or producing an incorrect program
    let has_unresolved = has_uncovered_placeholder(ctx, symbol);

    debug_assert!(
        !has_unresolved,
        "unresolved code reached codegen without an error (the first placeholder was made at {:?})",
        ctx.first_placeholder()
    );

    if has_unresolved {
        return Err(Error::UnresolvedCodegen);
    }

    // A function that's used as a value is compiled the same way, without debug metadata, to
    // the program that this compiles it to (see `compile_program` in `rue-hir`'s lowering), so
    // a change to one must be made to the other
    let root = entrypoint(ctx, symbol);
    let graph = DependencyGraph::build(ctx, root, options);

    let mut arena = Arena::new();
    let mut lowerer = Lowerer::new(ctx, &mut arena, &graph, options, root, base_path);

    if debug_metadata {
        lowerer = lowerer.with_debug_info();
    }

    let mut lir = lowerer.lower_main(&Environment::default());

    if let Some(too_deep) = lowerer.too_deep() {
        let srcloc = too_deep.srcloc.clone();
        let base_path = lowerer.base_path().to_path_buf();
        let kind = DiagnosticKind::LoweringTooDeep(MAX_LOWERING_DEPTH);

        // The location is only missing if none of the HIR being lowered has one, in which case
        // the symbol's name is the best place to point to
        let srcloc = srcloc.or_else(|| ctx.symbol(symbol).name()?.srcloc().cloned());

        let (diagnostic, message) = if let Some(srcloc) = srcloc {
            let diagnostic = Diagnostic::new(srcloc, kind, DiagnosticSeverity::Error);
            let message = diagnostic.message(&base_path);
            (diagnostic.clone(), message)
        } else {
            // No location means none of the HIR being lowered has one; point at the start of a
            // placeholder source so the diagnostic is still structured
            let source = Source::new(Arc::from(""), SourceKind::File("<generated>".to_string()));
            let diagnostic =
                Diagnostic::new(SrcLoc::new(source, 0..0), kind, DiagnosticSeverity::Error);
            let message = diagnostic.message(&base_path);
            (diagnostic.clone(), message)
        };

        return Err(Error::LoweringTooDeep {
            diagnostic: Box::new(diagnostic),
            message,
        });
    }

    let debug_info = lowerer.take_debug_info();

    let target = clvm_target(&options);
    let codegen_options = CodegenOptions {
        optimize_static_pairs: options.optimize_static_pairs,
        target,
    };

    let Some(mut debug_info) = debug_info else {
        if options.optimize_lir {
            lir = rue_lir::optimize(&mut arena, lir, target);
        }

        let ptr = rue_lir::codegen(&arena, allocator, lir, codegen_options)?;
        return Ok(Generated {
            ptr,
            debug_metadata: None,
        });
    };

    let base_path = lowerer.base_path().to_path_buf();

    if options.optimize_lir {
        lir = rue_lir::optimize_with_tags(&mut arena, lir, target, &mut debug_info.tags);
    }

    let (ptr, nodes) =
        rue_lir::codegen_with_tags(&arena, allocator, lir, codegen_options, &debug_info.tags)?;

    let metadata = build_debug_metadata(ctx, allocator, ptr, &debug_info, &nodes, &base_path)?;

    Ok(Generated {
        ptr,
        debug_metadata: Some(metadata),
    })
}
