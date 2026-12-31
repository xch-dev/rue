use std::collections::hash_map::Entry;
use std::collections::{HashMap, HashSet};
use std::path::{Path, PathBuf};

use indexmap::IndexMap;
use rowan::{TextRange, TextSize, TokenAtOffset};
use rue_ast::AstNode;
use rue_compiler::{
    CompiledExport, Compiler, CompletionContext, FileTree, SyntaxField, SyntaxItem, SyntaxItemKind,
    SyntaxMap,
};
use rue_diagnostic::{Source, SourceKind};
use rue_hir::{Declaration, FunctionKind, Item, Namespace, ScopeId, Symbol, SymbolId};
use rue_lexer::{Lexer, TokenKind};
use rue_options::CompilerOptions;
use rue_parser::{SyntaxKind, SyntaxToken, T};
use rue_types::{DISCRIMINANT_FIELD, Struct, Type, TypeId};
use tower_lsp_server::ls_types::{
    CompletionItem, CompletionItemKind, CompletionItemLabelDetails, CompletionList, Documentation,
    Location, MarkupContent, MarkupKind, Position,
};

mod auto_import;
mod auto_import_groups;
mod hints;
mod rename;
mod signature;
mod symbols;

pub use hints::{HintKind, HintOptions};
pub use rename::Rename;
pub use signature::Signatures;

use crate::paths::path_to_uri;
use crate::position::{position_to_offset, source_range};

#[derive(Debug, Clone)]
pub struct Scopes(Vec<ScopeId>);

/// What's shown on hover for one item at the cursor: its declaration, and its documentation.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Hovered {
    pub info: HoverInfo,
    pub documentation: Option<String>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum HoverInfo {
    Symbol(SymbolHoverInfo),
    Module(ModuleHoverInfo),
    Type(TypeHoverInfo),
    Struct(StructHoverInfo),
    Enum(EnumHoverInfo),
    Variant(VariantHoverInfo),
    Field(FieldHoverInfo),
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SymbolHoverInfo {
    pub name: String,
    pub kind: SymbolHoverKind,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum SymbolHoverKind {
    Binding {
        type_name: String,
    },
    Parameter {
        type_name: String,
    },
    Constant {
        type_name: String,
        inline: bool,
    },
    Function {
        signatures: Vec<String>,
        inline: bool,
    },
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ModuleHoverInfo {
    pub name: String,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TypeHoverInfo {
    pub name: String,
    pub inner_name: Option<String>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct StructHoverInfo {
    pub name: String,
    pub fields: Vec<FieldHoverInfo>,
    pub nil_terminated: bool,
    /// Whether it's a `tree struct`, whose fields are in a tree rather than a list.
    pub tree: bool,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct EnumHoverInfo {
    pub name: String,
    /// Whether it's a `tree enum`, whose variants have their fields in a tree. An enum without
    /// any fields has no tree, so it isn't one.
    pub tree: bool,
    /// Each variant, as it would be declared in the enum.
    pub variants: Vec<String>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct VariantHoverInfo {
    /// The variant's path, such as `Json::Bool`.
    pub name: String,
    /// The variant as it would be declared in its enum, without its name.
    pub declaration: String,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FieldHoverInfo {
    pub name: String,
    pub type_name: String,
}

/// Each field as it's declared, with a spread before the last one if the struct isn't nil
/// terminated.
pub fn field_declarations(fields: &[FieldHoverInfo], nil_terminated: bool) -> Vec<String> {
    fields
        .iter()
        .enumerate()
        .map(|(i, field)| {
            let spread = if !nil_terminated && i == fields.len() - 1 {
                "..."
            } else {
                ""
            };
            format!("{spread}{}: {}", field.name, field.type_name)
        })
        .collect()
}

/// Renders a hover item's declaration as Rue code, the same text the editor shows on hover.
pub fn hover_declaration(info: &HoverInfo) -> String {
    match info {
        HoverInfo::Symbol(info) => match &info.kind {
            SymbolHoverKind::Binding { type_name } => {
                format!("let {}: {type_name}", info.name)
            }
            SymbolHoverKind::Parameter { type_name } => {
                format!("{}: {type_name}", info.name)
            }
            SymbolHoverKind::Constant { type_name, inline } => format!(
                "{}const {}: {type_name}",
                if *inline { "inline " } else { "" },
                info.name
            ),
            SymbolHoverKind::Function { signatures, inline } => signatures
                .iter()
                .map(|signature| {
                    format!(
                        "{}fn {}{signature}",
                        if *inline { "inline " } else { "" },
                        info.name
                    )
                })
                .collect::<Vec<_>>()
                .join("\n"),
        },
        HoverInfo::Module(info) => format!("mod {}", info.name),
        HoverInfo::Type(info) => {
            if let Some(inner) = &info.inner_name {
                format!("type {} = {}", info.name, inner)
            } else {
                format!("type {}", info.name)
            }
        }
        HoverInfo::Struct(info) => format!(
            "{}struct {} {{\n{}\n}}",
            if info.tree { "tree " } else { "" },
            info.name,
            field_declarations(&info.fields, info.nil_terminated)
                .iter()
                .map(|field| format!("    {field},"))
                .collect::<Vec<String>>()
                .join("\n")
        ),
        HoverInfo::Enum(info) => {
            let tree = if info.tree { "tree " } else { "" };

            if info.variants.is_empty() {
                format!("{tree}enum {} {{}}", info.name)
            } else {
                format!(
                    "{tree}enum {} {{\n{}\n}}",
                    info.name,
                    info.variants
                        .iter()
                        .map(|variant| format!("    {variant},"))
                        .collect::<Vec<String>>()
                        .join("\n")
                )
            }
        }
        HoverInfo::Variant(info) => format!("{}{}", info.name, info.declaration),
        HoverInfo::Field(info) => format!("{}: {}", info.name, info.type_name),
    }
}

/// Something that can be declared and referenced, which is what navigation queries are about.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Target<'a> {
    Symbol(SymbolId),
    Type(TypeId),
    /// A field, by the type that contains it and its name.
    Field(TypeId, &'a str),
}

/// Whether an item declares or refers to its target.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Role {
    Declaration,
    /// A file that declares a module, whose span is the whole file.
    FileModule,
    Reference,
}

/// A project's compile, which answers queries about one of its files at a time. Queries can
/// allocate types, so they need the compiler mutably, and they run on the thread that owns it.
#[derive(Debug)]
pub struct Cache {
    ctx: Compiler,
    /// How many types the compile made, which [`Self::reset`] goes back to.
    types: usize,
    tree: FileTree,
    source: Source,
    syntax_map: SyntaxMap,
    /// The struct that declares the fields of each type that a field was used through, such as
    /// `Wrap` for a `Wrap<Int>`, so that every use of a field is about the same declaration.
    field_owners: HashMap<TypeId, TypeId>,
    /// The directory that the project is compiled from, if it's compiled from one, without any
    /// symbolic links in its path.
    root: Option<PathBuf>,
}

impl Cache {
    pub fn new(mut ctx: Compiler, tree: FileTree, source: Source, entrypoint: &Path) -> Self {
        let syntax_map = ctx.syntax_map().clone();

        let mut field_owners = HashMap::new();

        for item in syntax_map.items() {
            let (SyntaxItemKind::FieldDeclaration(field)
            | SyntaxItemKind::FieldReference(field)
            | SyntaxItemKind::FieldInitializer(field)) = &item.kind
            else {
                continue;
            };

            // A container that isn't a struct, such as a pair, is its own owner, which is also
            // remembered so that it's only worked out once
            if let Entry::Vacant(entry) = field_owners.entry(field.container) {
                entry.insert(field_owner(&mut ctx, field.container).unwrap_or(field.container));
            }
        }

        Self {
            types: ctx.types().len(),
            ctx,
            tree,
            source,
            syntax_map,
            field_owners,
            root: entrypoint.canonicalize().ok().filter(|root| root.is_dir()),
        }
    }

    /// What an item is about and its role, for the items that navigation queries can go to.
    fn classify<'a>(&self, kind: &'a SyntaxItemKind) -> Option<(Target<'a>, Role)> {
        let field = |field: &'a SyntaxField| {
            let owner = self.field_owners.get(&field.container);
            Target::Field(*owner.unwrap_or(&field.container), &field.name)
        };

        match kind {
            SyntaxItemKind::SymbolDeclaration(symbol) => {
                Some((Target::Symbol(*symbol), Role::Declaration))
            }
            SyntaxItemKind::FileModule(symbol) => Some((Target::Symbol(*symbol), Role::FileModule)),
            SyntaxItemKind::SymbolReference(symbol) => {
                Some((Target::Symbol(*symbol), Role::Reference))
            }
            SyntaxItemKind::TypeDeclaration(ty) => Some((Target::Type(*ty), Role::Declaration)),
            SyntaxItemKind::TypeReference(ty) => Some((Target::Type(*ty), Role::Reference)),
            SyntaxItemKind::FieldDeclaration(declared) => {
                Some((field(declared), Role::Declaration))
            }
            SyntaxItemKind::FieldReference(used) | SyntaxItemKind::FieldInitializer(used) => {
                Some((field(used), Role::Reference))
            }
            SyntaxItemKind::Call(_)
            | SyntaxItemKind::Scope(_)
            | SyntaxItemKind::CompletionContext(_) => None,
        }
    }

    /// Forgets the types that the last query made, such as to name a type, which nothing uses once
    /// it's answered. They would otherwise add up until the project is compiled again.
    pub fn reset(&mut self) {
        self.ctx.truncate_types(self.types);
    }

    /// The options that the project was compiled with.
    pub fn options(&self) -> &CompilerOptions {
        self.ctx.options()
    }

    /// Sets the file that queries are about.
    pub fn set_source(&mut self, source: Source) {
        self.source = source;
    }

    /// The file that queries are about.
    pub fn source(&self) -> &Source {
        &self.source
    }

    /// The project's files, which the sources of query results come from.
    pub fn tree(&self) -> &FileTree {
        &self.tree
    }

    pub fn position(&self, position: Position) -> usize {
        position_to_offset(
            self.source.line_index_with_carriage_returns(),
            &self.source.text,
            position,
        )
    }

    /// The scopes that are visible at the index, innermost first, so that a name that's shadowed
    /// resolves to the innermost declaration: the innermost scope that contains it, and the scopes
    /// it's in. An inline module doesn't see the scopes of the module it's in, though its text is
    /// inside of them.
    pub fn scopes(&self, index: usize) -> Scopes {
        self.scopes_in(&self.source.kind, index)
    }

    /// The scopes that are visible at the index of a file, like [`Self::scopes`].
    fn scopes_in(&self, kind: &SourceKind, index: usize) -> Scopes {
        // Every scope that contains the index is nested in or equal to the others, so the narrower
        // one is the inner one. Of scopes with the same span, the first one exited (which is added
        // to the syntax map first) is the innermost.
        let innermost = innermost_scope(
            self.syntax_map
                .items()
                .filter(|item| item.source_kind == *kind)
                .filter_map(|item| match item.kind {
                    SyntaxItemKind::Scope(scope) => Some((item.span, scope)),
                    _ => None,
                }),
            index,
        );

        self.scope_chain(innermost)
    }

    /// A scope and the scopes that it's in, innermost first.
    fn scope_chain(&self, innermost: Option<ScopeId>) -> Scopes {
        let mut visible = Vec::new();
        let mut current = innermost;

        while let Some(scope) = current {
            visible.push(scope);
            current = self.ctx.scope(scope).parent();
        }

        Scopes(visible)
    }

    fn completion_context(&self, index: usize) -> (CompletionContext, CompletionContext) {
        let mut first = CompletionContext::Document;
        let mut second = CompletionContext::Document;
        let mut has_first = false;

        for item in self
            .syntax_map
            .items()
            .filter(|item| item.source_kind == self.source.kind)
            .collect::<Vec<_>>()
            .into_iter()
            .rev()
        {
            let SyntaxItemKind::CompletionContext(context) = &item.kind else {
                continue;
            };

            if contains(item.span, index) {
                if has_first {
                    second = context.clone();
                    break;
                }

                first = context.clone();
                has_first = true;
            }
        }

        // When a type or expression is missing entirely, there's no node to provide a completion
        // context, so it's worked out from the token before the cursor.
        match self.expected_context(index) {
            Some(CompletionContext::Type) if !matches!(first, CompletionContext::Type) => {
                (CompletionContext::Type, first)
            }
            Some(CompletionContext::Statement) => (CompletionContext::Statement, first),
            Some(CompletionContext::Expression)
                if matches!(
                    first,
                    CompletionContext::Document
                        | CompletionContext::Item
                        | CompletionContext::Statement
                        | CompletionContext::StructFields {
                            specified_fields: Some(_),
                            ..
                        }
                ) =>
            {
                (CompletionContext::Expression, first)
            }
            _ => (first, second),
        }
    }

    /// The tokens that touch the offset, of which there are two if it's between them.
    fn tokens_at(&self, offset: TextSize) -> TokenAtOffset<SyntaxToken> {
        self.tree
            .find(&self.source.kind)
            .map_or(TokenAtOffset::None, |file| {
                file.document.syntax().token_at_offset(offset)
            })
    }

    /// The context that the token before the cursor must be followed by, if it's a type or an
    /// expression.
    fn expected_context(&self, index: usize) -> Option<CompletionContext> {
        let offset = TextSize::from(index as u32);

        let mut token = match self.tokens_at(offset) {
            TokenAtOffset::None => return None,
            TokenAtOffset::Single(token) | TokenAtOffset::Between(token, _) => token,
        };

        while token.kind().is_trivia() || token.text_range().end() > offset {
            token = token.prev_token()?;
        }

        let parent = token.parent().map(|parent| parent.kind());

        match token.kind() {
            // The `as` of a match arm is followed by a binding, whose names are new ones
            T![as] if parent == Some(SyntaxKind::MatchArm) => Some(CompletionContext::Statement),
            T![->] | T![as] | T![is] => Some(CompletionContext::Type),
            T![:]
                if matches!(
                    parent,
                    Some(
                        SyntaxKind::FunctionParameter
                            | SyntaxKind::LambdaParameter
                            | SyntaxKind::LambdaExpr
                            | SyntaxKind::ConstantItem
                            | SyntaxKind::LetStmt
                            | SyntaxKind::StructField
                            | SyntaxKind::ForFold
                    )
                ) =>
            {
                Some(CompletionContext::Type)
            }
            T![=] if parent == Some(SyntaxKind::TypeAliasItem) => Some(CompletionContext::Type),
            T![=]
                if matches!(
                    parent,
                    Some(SyntaxKind::LetStmt | SyntaxKind::ConstantItem | SyntaxKind::ForFold)
                ) =>
            {
                Some(CompletionContext::Expression)
            }
            // A match arm starts with its pattern, which is a type, and ends with its value
            T!['{'] | T![,] if parent == Some(SyntaxKind::MatchExpr) => {
                Some(CompletionContext::Type)
            }
            T![=>] if parent == Some(SyntaxKind::MatchArm) => Some(CompletionContext::Expression),
            T![return] | T![assert] | T![raise] | T![if] | T![match] => {
                Some(CompletionContext::Expression)
            }
            // The message of an `assert` comes after its condition
            T![,] if parent == Some(SyntaxKind::AssertStmt) => Some(CompletionContext::Expression),
            // The list of a `for` comes after `in`, which is an identifier there
            SyntaxKind::Ident if parent == Some(SyntaxKind::ForClause) && token.text() == "in" => {
                Some(CompletionContext::Expression)
            }
            // A spread in a struct initializer is the value it's updated from, rather than the
            // name of a field
            T![...] if parent == Some(SyntaxKind::StructInitializerSpread) => {
                Some(CompletionContext::Expression)
            }
            // The names in the header of a `for` are new ones: the item after `for`, or after
            // the `,` before another list, what's left of the list after the `,` in a clause,
            // and the result after `fold`
            T![for] => Some(CompletionContext::Statement),
            T![,] if matches!(parent, Some(SyntaxKind::ForExpr | SyntaxKind::ForClause)) => {
                Some(CompletionContext::Statement)
            }
            SyntaxKind::Ident if parent == Some(SyntaxKind::ForFold) && token.text() == "fold" => {
                Some(CompletionContext::Statement)
            }
            _ => None,
        }
    }

    /// Whether the index is directly after the `..` of a slice (`value[start..end]`).
    fn after_range(&self, index: usize) -> bool {
        let offset = TextSize::from(index as u32);

        self.tokens_at(offset)
            .any(|token| token.kind() == T![..] && token.text_range().end() == offset)
    }

    /// Whether the index is inside a string or a comment, where names aren't completed. The end
    /// of a line comment, or of a string or block comment that isn't terminated, is still inside
    /// of it.
    fn in_string_or_comment(&self, index: usize) -> bool {
        let offset = TextSize::from(index as u32);

        self.tokens_at(offset).any(|token| {
            if !matches!(
                token.kind(),
                SyntaxKind::String | SyntaxKind::LineComment | SyntaxKind::BlockComment
            ) {
                return false;
            }

            // The parser doesn't keep whether a token is terminated, so it's lexed again. A line
            // comment includes the line break, so the start of the next line isn't inside of it.
            let terminated = match Lexer::new(token.text()).next().map(|token| token.kind) {
                Some(
                    TokenKind::String { is_terminated } | TokenKind::BlockComment { is_terminated },
                ) => is_terminated,
                Some(TokenKind::LineComment) => token.text().ends_with('\n'),
                _ => false,
            };

            let range = token.text_range();

            range.start() < offset && (offset < range.end() || !terminated)
        })
    }

    /// The identifier that the cursor is in or at the end of.
    fn identifier_at(&self, index: usize) -> Option<String> {
        let offset = TextSize::from(index as u32);

        self.tokens_at(offset)
            .find(|token| token.kind() == SyntaxKind::Ident)
            .map(|token| token.text().to_string())
    }

    fn partial_identifier(&self, index: usize) -> Option<String> {
        let mut source = self.source.text[..index].to_string();
        let mut ident = String::new();

        while let Some(c) = source.pop() {
            if matches!(c, 'a'..='z' | 'A'..='Z' | '0'..='9' | '_') {
                ident.insert(0, c);
            } else {
                break;
            }
        }

        if ident.chars().next()?.is_ascii_digit() {
            return None;
        }

        Some(ident)
    }

    pub fn completions(&mut self, scopes: &Scopes, index: usize) -> CompletionList {
        if self.in_string_or_comment(index) {
            return CompletionList::default();
        }

        let (context, subcontext) = self.completion_context(index);

        let before = self.source.text.get(..index).unwrap_or_default();

        if before.ends_with(':')
            && (!before.ends_with("::")
                || !matches!(context, CompletionContext::ModuleExports { .. }))
        {
            return CompletionList::default();
        }

        // A `.` is followed by a field, unless it's the end of a spread or of the `..` of a
        // slice, which are followed by an expression
        if before.ends_with('.')
            && !before.ends_with("...")
            && !matches!(context, CompletionContext::StructFields { .. })
            && !self.after_range(index)
        {
            return CompletionList::default();
        }

        let partial = self.partial_identifier(index).unwrap_or_default();

        let mut scored_items = Vec::new();
        // Values and modules are both symbols, but are in different namespaces, so a value and
        // a module can have the same name
        let mut symbol_names = HashSet::new();
        let mut type_names = HashSet::new();

        if let CompletionContext::StructFields {
            ty,
            mut specified_fields,
        } = context.clone()
        {
            // The field that the cursor is in is still being written, so it's still completed,
            // rather than only the other fields that match its name, which would replace it when
            // the completion is accepted. Only one of its names is removed, so a field that's
            // also written somewhere else is still left out.
            if let Some(fields) = &mut specified_fields
                && let Some(name) = self.identifier_at(index)
                && let Some(position) = fields.iter().position(|field| *field == name)
            {
                fields.swap_remove(position);
            }

            let mut semantic = rue_types::unwrap_semantic(self.ctx.types_mut(), ty, true);

            // A union of instances of the same struct has its fields, each of which is the union
            // of the field in each of them
            if matches!(self.ctx.ty(semantic), Type::Union(_))
                && let Some(structs) = rue_types::extract_structs(self.ctx.types_mut(), semantic)
            {
                let inners = structs.iter().map(|ty| ty.inner).collect();
                let inner = rue_types::union_of_parts(self.ctx.types_mut(), inners);
                let ty = structs[0].clone();
                semantic = self.ctx.alloc_type(Type::Struct(Struct { inner, ..ty }));
            }

            let mut fields = IndexMap::new();

            match self.ctx.ty(semantic) {
                Type::Struct(_) => {
                    for field in self
                        .struct_fields(scopes, semantic)
                        .into_iter()
                        .flat_map(|(fields, _)| fields)
                    {
                        let documentation = self.field_documentation(semantic, &field.name);
                        fields.insert(field.name, (field.type_name, documentation));
                    }
                }
                Type::Atom(_) => {
                    let ty = self.ctx.builtins().types.int;
                    let type_name = self.type_name(scopes, ty);
                    fields.insert("length".to_string(), (type_name, None));
                }
                Type::Pair(_) | Type::Union(_) => {
                    let pairs = rue_types::extract_plain_pairs(self.ctx.types_mut(), ty);

                    if !pairs.is_empty() {
                        let first = pairs.iter().map(|pair| pair.first).collect();
                        let first = rue_types::union_of_parts(self.ctx.types_mut(), first);

                        let rest = pairs.iter().map(|pair| pair.rest).collect();
                        let rest = rue_types::union_of_parts(self.ctx.types_mut(), rest);

                        let first = self.type_name(scopes, first);
                        let rest = self.type_name(scopes, rest);

                        fields.insert("first".to_string(), (first, None));
                        fields.insert("rest".to_string(), (rest, None));
                    }
                }
                _ => {}
            }

            for (field, (field_type, documentation)) in fields {
                if specified_fields
                    .as_ref()
                    .is_some_and(|fields| fields.contains(&field))
                {
                    continue;
                }

                if let Some(score) = fuzzy_match(&partial, &field) {
                    scored_items.push((
                        score,
                        documented(
                            create_completion_item(
                                field,
                                Some(CompletionItemKind::FIELD),
                                Some(field_type),
                            ),
                            documentation,
                        ),
                    ));
                }
            }
        }

        if let CompletionContext::ModuleExports {
            module,
            allow_super,
            members,
        } = context.clone()
        {
            if allow_super && let Some(score) = fuzzy_match(&partial, "super") {
                scored_items.push((
                    score,
                    create_completion_item(
                        "super".to_string(),
                        Some(CompletionItemKind::MODULE),
                        None,
                    ),
                ));
            }

            let scope = self.ctx.module(module).scope;

            // A module that `super` or `project` names contains the code, so its private items and
            // a file's sibling modules can be used too.
            // A failed import's name isn't anything that could be used
            let items = |namespace| {
                let mut items = if members {
                    self.ctx.module_members(scope, namespace)
                } else {
                    self.ctx.scope(scope).exported_items(namespace)
                };

                items.retain(|&(_, item)| !self.ctx.is_error_item(item));
                items
            };

            let symbols = [Namespace::Value, Namespace::Module]
                .into_iter()
                .flat_map(items)
                .filter_map(|(name, item)| symbol_item(name, item))
                .collect::<Vec<_>>();

            let types = items(Namespace::Type)
                .into_iter()
                .filter_map(|(name, item)| Some((name, item.ty()?)))
                .collect::<Vec<_>>();

            for (name, symbol, is_module) in symbols {
                if !symbol_names.insert((name.clone(), is_module)) {
                    continue;
                }

                if let Some(score) = fuzzy_match(&partial, &name)
                    && self.completes_symbol(&subcontext, symbol, is_module)
                {
                    let item = if is_module {
                        Item::Module(symbol)
                    } else {
                        Item::Value(symbol)
                    };
                    let item = self.module_completion(scopes, scope, name, item);
                    scored_items.push((score, item));
                }
            }

            for (name, ty) in types {
                if !type_names.insert(name.clone()) {
                    continue;
                }

                if !self.completes_type(&subcontext, ty, &name, &symbol_names) {
                    continue;
                }

                if let Some(score) = fuzzy_match(&partial, &name) {
                    let item = self.module_completion(scopes, scope, name, Item::Type(ty));
                    scored_items.push((score, item));
                }
            }
        }

        if matches!(
            context,
            CompletionContext::Expression | CompletionContext::Type
        ) {
            for keyword in ["super", "project"] {
                if let Some(score) = fuzzy_match(&partial, keyword) {
                    scored_items.push((
                        score,
                        create_completion_item(
                            keyword.to_string(),
                            Some(CompletionItemKind::MODULE),
                            None,
                        ),
                    ));
                }
            }
        }

        for scope in &scopes.0 {
            let scope = self.ctx.scope(*scope);

            // A failed import's name isn't anything that could be used
            let symbols = [Namespace::Value, Namespace::Module]
                .into_iter()
                .flat_map(|namespace| scope.items(namespace))
                .filter(|&(_, item)| !self.ctx.is_error_item(item))
                .filter_map(|(name, item)| symbol_item(name, item))
                .collect::<Vec<_>>();

            let types = scope
                .type_names()
                .filter_map(|name| Some((name.to_string(), scope.ty(name)?)))
                .filter(|&(_, ty)| !self.ctx.is_error_item(Item::Type(ty)))
                .collect::<Vec<_>>();

            for (name, symbol, is_module) in symbols {
                if !symbol_names.insert((name.clone(), is_module)) {
                    continue;
                }

                if let Some(score) = fuzzy_match(&partial, &name)
                    && self.completes_symbol(&context, symbol, is_module)
                {
                    // The type is looked up from the cursor's scopes, like on hover, so that it's
                    // narrowed by the conditions the cursor is inside of
                    let detail = (!is_module).then(|| {
                        let ty = self.symbol_type(scopes, symbol);
                        self.symbol_detail(scopes, symbol, ty)
                    });
                    let kind = self.symbol_kind(symbol);
                    let documentation = self.documentation(Declaration::Symbol(symbol));
                    let item =
                        documented(create_completion_item(name, kind, detail), documentation);
                    scored_items.push((score, item));
                }
            }

            for (name, ty) in types {
                if !type_names.insert(name.clone()) {
                    continue;
                }

                if !self.completes_type(&context, ty, &name, &symbol_names) {
                    continue;
                }

                if let Some(score) = fuzzy_match(&partial, &name) {
                    let type_name = self.inner_type(ty).map(|ty| self.type_name(scopes, ty));
                    let kind = self.type_kind(ty);
                    let documentation = self.documentation(Declaration::Type(ty));
                    let item = create_completion_item(name, Some(kind), type_name);
                    scored_items.push((score, documented(item, documentation)));
                }
            }
        }

        // Sort by score in descending order
        scored_items.sort_by(|(a, _), (b, _)| b.cmp(a));

        let mut items = scored_items
            .into_iter()
            .map(|(_, item)| item)
            .collect::<Vec<_>>();
        if !partial.is_empty()
            && matches!(
                context,
                CompletionContext::Expression
                    | CompletionContext::Type
                    | CompletionContext::StructFields {
                        specified_fields: Some(_),
                        ..
                    }
            )
        {
            let imports = self.auto_imports(scopes, index, &partial, &context);
            if !imports.is_empty() {
                items.extend(imports);
                // Preserve local priority in clients that otherwise sort by label.
                for (rank, item) in items.iter_mut().enumerate() {
                    item.sort_text = Some(format!("{rank:010}"));
                }
            }
        }
        // Clients filtering a complete list locally would never request the imports
        // that become available on the first keystroke.
        let is_incomplete = partial.is_empty()
            && matches!(
                context,
                CompletionContext::Expression | CompletionContext::Type
            );
        CompletionList {
            is_incomplete,
            items,
        }
    }

    fn module_completion(
        &mut self,
        scopes: &Scopes,
        scope: ScopeId,
        name: String,
        item: Item,
    ) -> CompletionItem {
        let (kind, detail) = match item {
            Item::Type(ty) => (
                Some(self.type_kind(ty)),
                self.inner_type(ty).map(|ty| self.type_name(scopes, ty)),
            ),
            Item::Module(symbol) => (self.symbol_kind(symbol), None),
            Item::Value(symbol) => {
                let ty = self.ctx.symbol_type_in(scope, symbol);
                (
                    self.symbol_kind(symbol),
                    Some(self.symbol_detail(scopes, symbol, ty)),
                )
            }
        };
        documented(
            create_completion_item(name, kind, detail),
            self.documentation(item.into()),
        )
    }

    /// The documentation of a declaration, or of the one that references to it are shown as.
    pub(crate) fn documentation(&self, declaration: Declaration) -> Option<String> {
        let declaration = self.ctx.reference_target(declaration);
        self.ctx.documentation(declaration).map(str::to_string)
    }

    /// The documentation of a struct or enum variant, which can be reached through the struct with
    /// its generic types filled in, which isn't the type it's declared as.
    pub(crate) fn struct_documentation(&mut self, ty: TypeId) -> Option<String> {
        let declared = self.declared_struct(ty);
        self.documentation(Declaration::Type(declared))
    }

    /// The documentation of a field of a struct or enum variant, which can be reached through the
    /// struct with its generic types filled in, which isn't the type it's declared in.
    pub(crate) fn field_documentation(&mut self, container: TypeId, field: &str) -> Option<String> {
        let declared = self.declared_struct(container);
        self.ctx
            .field_documentation(declared, field)
            .map(str::to_string)
    }

    /// The struct that declares the fields of a type (see `field_owner`), or the type itself.
    fn declared_struct(&mut self, ty: TypeId) -> TypeId {
        if let Some(&owner) = self.field_owners.get(&ty) {
            return owner;
        }

        field_owner(&mut self.ctx, ty).unwrap_or(ty)
    }

    pub fn hover(&mut self, scopes: &Scopes, index: usize) -> Vec<Hovered> {
        let mut infos = Vec::new();

        let items = self
            .items_at(index)
            .into_iter()
            .map(|item| item.kind.clone())
            .collect::<Vec<_>>();

        for kind in items {
            match kind {
                SyntaxItemKind::SymbolDeclaration(symbol)
                | SyntaxItemKind::SymbolReference(symbol) => {
                    let Some(name) = self.symbol_name(scopes, symbol) else {
                        continue;
                    };

                    let documentation = self.documentation(Declaration::Symbol(symbol));

                    let info = if let Symbol::Module(_) = self.ctx.symbol(symbol) {
                        HoverInfo::Module(ModuleHoverInfo { name })
                    } else {
                        let kind = self.symbol_hover_kind(scopes, symbol);
                        HoverInfo::Symbol(SymbolHoverInfo { name, kind })
                    };

                    infos.push(Hovered {
                        info,
                        documentation,
                    });
                }
                SyntaxItemKind::TypeDeclaration(ty) | SyntaxItemKind::TypeReference(ty) => {
                    let documentation = self.documentation(Declaration::Type(ty));

                    let info = if self.ctx.enum_variants(ty).is_some() {
                        HoverInfo::Enum(self.enum_hover(scopes, ty))
                    } else if let Some(info) = self.variant_hover(scopes, ty) {
                        HoverInfo::Variant(info)
                    } else if let Some((fields, nil_terminated)) = self.struct_fields(scopes, ty) {
                        HoverInfo::Struct(StructHoverInfo {
                            name: self.declared_type_name(scopes, ty),
                            fields,
                            nil_terminated,
                            tree: self.is_tree(ty),
                        })
                    } else {
                        HoverInfo::Type(TypeHoverInfo {
                            name: self.declared_type_name(scopes, ty),
                            inner_name: self.inner_type(ty).map(|ty| self.type_name(scopes, ty)),
                        })
                    };

                    infos.push(Hovered {
                        info,
                        documentation,
                    });
                }
                SyntaxItemKind::FieldDeclaration(field)
                | SyntaxItemKind::FieldReference(field)
                | SyntaxItemKind::FieldInitializer(field) => {
                    let documentation = self.field_documentation(field.container, &field.name);

                    infos.push(Hovered {
                        info: HoverInfo::Field(FieldHoverInfo {
                            type_name: self.type_name(scopes, field.ty),
                            name: field.name,
                        }),
                        documentation,
                    });
                }
                SyntaxItemKind::Call(_)
                | SyntaxItemKind::Scope(_)
                | SyntaxItemKind::CompletionContext(_)
                | SyntaxItemKind::FileModule(_) => {}
            }
        }

        // The same item can be added more than once, such as when code is compiled for each place
        // it's used, so it's only shown once
        let mut unique = Vec::new();

        for info in infos {
            if !unique.contains(&info) {
                unique.push(info);
            }
        }

        unique
    }

    /// Going to the definition of a reference lists its declarations, and going to the definition
    /// of a declaration lists its references, so that either can be reached from the other.
    pub fn definitions(&self, index: usize) -> Vec<Location> {
        let Some((target, role)) = self.target_at(index) else {
            return Vec::new();
        };

        let roles: &[Role] = match role {
            Role::Reference => &[Role::Declaration, Role::FileModule],
            Role::Declaration | Role::FileModule => &[Role::Reference],
        };

        self.locations(target, roles)
    }

    /// Where the item at the index is defined (or, at a declaration, where it's referenced), as
    /// `(source, span, role)` pairs — the same targets as [`Self::definitions`], but the standard
    /// library included, since a command-line tool can point at its sources, and as plain data
    /// rather than LSP locations.
    pub fn definition_spans(&self, index: usize) -> Vec<(SourceKind, TextRange, Role)> {
        let Some((target, role)) = self.target_at(index) else {
            return Vec::new();
        };

        let roles: &[Role] = match role {
            Role::Reference => &[Role::Declaration, Role::FileModule],
            Role::Declaration | Role::FileModule => &[Role::Reference],
        };

        self.target_spans(target, roles)
    }

    /// The items with the target and one of the roles, sorted by file and position and without
    /// duplicates.
    fn target_spans(
        &self,
        target: Target<'_>,
        roles: &[Role],
    ) -> Vec<(SourceKind, TextRange, Role)> {
        let mut spans: Vec<(SourceKind, TextRange, Role)> = self
            .syntax_map
            .items()
            .filter_map(|item| {
                self.classify(&item.kind)
                    .filter(|(other, role)| *other == target && roles.contains(role))
                    .map(|(_, role)| (item.source_kind.clone(), item.span, role))
            })
            .collect();

        let mut seen = HashSet::new();
        spans.retain(|span| seen.insert((span.0.clone(), span.1)));
        spans.sort_by(|a, b| {
            (a.0.display(Path::new("")), a.1.start(), a.1.end()).cmp(&(
                b.0.display(Path::new("")),
                b.1.start(),
                b.1.end(),
            ))
        });
        spans
    }

    /// Every declaration item (symbol, type or field) with the given name in the sources the
    /// predicate accepts, as `(declaration, source, span)`, for tools that look a name up instead
    /// of a position.
    pub fn declarations_named(
        &self,
        name: &str,
        source: impl Fn(&SourceKind) -> bool,
    ) -> Vec<(Declaration, SourceKind, TextRange)> {
        // A name matches a declaration's own name (parameters only have one of those), its
        // declaration name, or a variant's short name (`A` for `Kind::A`)
        let named = |declaration: Declaration| {
            if let Declaration::Symbol(symbol) = declaration
                && self
                    .ctx
                    .symbol(symbol)
                    .name()
                    .is_some_and(|symbol_name| symbol_name.text() == name)
            {
                return true;
            }

            self.ctx
                .declaration_name(declaration)
                .is_some_and(|declared| {
                    let declared = declared.text();
                    declared == name || declared.ends_with(&format!("::{name}"))
                })
        };

        self.syntax_map
            .items()
            .filter(|item| {
                source(&item.source_kind)
                    && match &item.kind {
                        SyntaxItemKind::SymbolDeclaration(symbol) => {
                            named(Declaration::Symbol(*symbol))
                        }
                        SyntaxItemKind::TypeDeclaration(ty) => named(Declaration::Type(*ty)),
                        SyntaxItemKind::FieldDeclaration(field) => field.name == name,
                        _ => false,
                    }
            })
            .map(|item| {
                let declaration = match &item.kind {
                    SyntaxItemKind::SymbolDeclaration(symbol) => Declaration::Symbol(*symbol),
                    SyntaxItemKind::TypeDeclaration(ty) => Declaration::Type(*ty),
                    SyntaxItemKind::FieldDeclaration(field) => {
                        // A field isn't a declaration on its own; it's declared by its container
                        Declaration::Type(field.container)
                    }
                    _ => unreachable!("only declarations are collected above"),
                };
                (declaration, item.source_kind.clone(), item.span)
            })
            .collect()
    }

    /// What a symbol is, such as a constant or a function.
    pub fn symbol(&self, symbol: SymbolId) -> &Symbol {
        self.ctx.symbol(symbol)
    }

    /// The name of a type, as it's written in the source, without a scope to prefer names from.
    pub fn type_name_of(&mut self, ty: TypeId) -> String {
        self.ctx.type_name(ty)
    }

    /// Compiles a symbol to the program that computes its value, like
    /// [`FileTree::compile_symbol`].
    pub fn compile_symbol(
        &mut self,
        allocator: &mut clvmr::Allocator,
        symbol: SymbolId,
        base_path: &Path,
    ) -> Result<CompiledExport, rue_compiler::Error> {
        self.tree
            .compile_symbol(&mut self.ctx, allocator, symbol, base_path)
    }

    /// The name of every declaration in the sources the predicate accepts, for suggestions when a
    /// looked-up name isn't found. Parameters are named by their symbol name (their declaration
    /// name is none), and variants by both their full and their short name.
    pub fn declaration_names(&self, source: impl Fn(&SourceKind) -> bool) -> Vec<String> {
        let mut names: Vec<String> = self
            .syntax_map
            .items()
            .filter(|item| source(&item.source_kind))
            .flat_map(|item| match &item.kind {
                SyntaxItemKind::SymbolDeclaration(symbol) => {
                    let mut names: Vec<String> = self
                        .ctx
                        .symbol(*symbol)
                        .name()
                        .map(|name| vec![name.text().to_string()])
                        .unwrap_or_default();
                    names.extend(
                        self.ctx
                            .declaration_name(Declaration::Symbol(*symbol))
                            .map(|name| name.text().to_string()),
                    );
                    names
                }
                SyntaxItemKind::TypeDeclaration(ty) => self
                    .ctx
                    .declaration_name(Declaration::Type(*ty))
                    .map(|name| {
                        let name = name.text().to_string();
                        // A variant's short name, such as `A` for `Kind::A`
                        let short = name.rsplit("::").next().unwrap_or_default().to_string();

                        if short != name && !short.is_empty() {
                            vec![name, short]
                        } else {
                            vec![name]
                        }
                    })
                    .unwrap_or_default(),
                SyntaxItemKind::FieldDeclaration(field) => vec![field.name.clone()],
                _ => Vec::new(),
            })
            .collect();

        names.sort();
        names.dedup();
        names
    }

    /// The items that the standard library's modules export, as `(name, declaration, source,
    /// span)`, for tools that look a standard-library name up. This uses the exported names, so
    /// it finds re-exports like the condition variants' `CreateCoin` (`export Condition::*`).
    pub fn std_exports(&self) -> Vec<(String, Declaration, SourceKind, TextRange)> {
        let module_items: Vec<(SymbolId, SourceKind, TextRange)> = self
            .syntax_map
            .items()
            .filter(|item| matches!(item.source_kind, SourceKind::Std(_)))
            .filter_map(|item| match item.kind {
                SyntaxItemKind::FileModule(module) => {
                    Some((module, item.source_kind.clone(), item.span))
                }
                _ => None,
            })
            .collect();

        let mut out = Vec::new();

        for (module, _, _) in &module_items {
            let module = *module;
            let scope = self.ctx.module(module).scope;

            for namespace in Namespace::ALL {
                for (name, item) in self.ctx.scope(scope).exported_items(namespace) {
                    let declaration = match item {
                        Item::Value(symbol) | Item::Module(symbol) => Declaration::Symbol(symbol),
                        Item::Type(ty) => Declaration::Type(ty),
                    };

                    let declared =
                        self.syntax_map
                            .items()
                            .find(|other| match (&other.kind, declaration) {
                                (
                                    SyntaxItemKind::SymbolDeclaration(symbol),
                                    Declaration::Symbol(decl),
                                ) => symbol == &decl,
                                (SyntaxItemKind::TypeDeclaration(ty), Declaration::Type(decl)) => {
                                    ty == &decl
                                }
                                _ => false,
                            });

                    if let Some(item) = declared {
                        out.push((name, declaration, item.source_kind.clone(), item.span));
                    }
                }
            }
        }

        // The modules themselves, so that `rue doc utils` documents the module — unless an item
        // with the same name exists, such as the `tree_hash` function in `tree_hash.rue`
        for (module, kind, span) in &module_items {
            if let Some(name) = self.ctx.symbol(*module).name() {
                let name = name.text().to_string();

                if !out.iter().any(|(other, ..)| *other == name) {
                    out.push((name, Declaration::Symbol(*module), kind.clone(), *span));
                }
            }
        }

        out.sort_by(|a, b| a.0.cmp(&b.0));

        let mut seen = HashSet::new();
        out.retain(|entry| seen.insert((entry.0.clone(), entry.1)));
        out
    }

    /// The names a module exports, for documenting the module itself.
    pub fn module_exports(&self, module: SymbolId) -> Vec<String> {
        let scope = self.ctx.module(module).scope;

        let mut names: Vec<String> = Namespace::ALL
            .iter()
            .flat_map(|namespace| self.ctx.scope(scope).exported_items(*namespace))
            .map(|(name, _)| name)
            .collect();

        names.sort();
        names.dedup();
        names
    }

    /// Whether the item at the index is a declaration or a reference.
    pub fn role_at(&self, index: usize) -> Option<Role> {
        self.target_at(index).map(|(_, role)| role)
    }

    /// Whether the name is the declaration's exact name, rather than a variant's short name
    /// (`A` for `Kind::A`).
    pub fn is_exact_name(&self, declaration: Declaration, name: &str) -> bool {
        if let Declaration::Symbol(symbol) = declaration
            && self
                .ctx
                .symbol(symbol)
                .name()
                .is_some_and(|symbol_name| symbol_name.text() == name)
        {
            return true;
        }

        self.ctx
            .declaration_name(declaration)
            .is_some_and(|declared| declared.text() == name)
    }

    /// The names of the builtin values and types, for suggestions.
    pub fn builtin_names(&self) -> Vec<String> {
        let scope = self.ctx.builtins().scope;

        let mut names: Vec<String> = Namespace::ALL
            .iter()
            .flat_map(|namespace| self.ctx.scope(scope).items(*namespace))
            .map(|(name, _)| name)
            .collect();

        names.sort();
        names.dedup();
        names
    }

    /// A builtin value or type with the name, as its declarations (signatures for a builtin
    /// function, `type ...` for a builtin type) and its documentation, if it's one.
    pub fn builtin(&self, name: &str) -> Option<(Vec<String>, Option<String>)> {
        let scope = self.ctx.builtins().scope;

        if let Some(Item::Value(symbol)) = self.ctx.scope(scope).item(Namespace::Value, name)
            && let Symbol::Builtin(builtin) = self.ctx.symbol(symbol)
        {
            let declarations = builtin
                .signatures()
                .iter()
                .map(|signature| format!("fn {name}{signature}"))
                .collect();
            let documentation = rue_hir::builtin_symbol_documentation(name).map(str::to_string);
            return Some((declarations, documentation));
        }

        if self.ctx.scope(scope).item(Namespace::Type, name).is_some() {
            let documentation = rue_hir::builtin_type_documentation(name).map(str::to_string);
            return Some((vec![format!("type {name}")], documentation));
        }

        None
    }

    pub fn references(&self, index: usize, include_declaration: bool) -> Vec<Location> {
        let Some((target, _)) = self.target_at(index) else {
            return Vec::new();
        };

        // A file module's declaration is the whole file, which isn't a useful reference
        let roles: &[Role] = if include_declaration {
            &[Role::Reference, Role::Declaration]
        } else {
            &[Role::Reference]
        };

        self.locations(target, roles)
    }

    /// The items at the index, in the order they were added. Several items can share a span, such
    /// as the binding and the field in the struct initializer `Point { x }`.
    fn items_at(&self, index: usize) -> Vec<&SyntaxItem> {
        let items = self
            .syntax_map
            .items()
            .filter(|item| {
                item.source_kind == self.source.kind
                    && contains(item.span, index)
                    && match item.kind {
                        SyntaxItemKind::SymbolDeclaration(_)
                        | SyntaxItemKind::SymbolReference(_)
                        | SyntaxItemKind::TypeDeclaration(_)
                        | SyntaxItemKind::TypeReference(_)
                        | SyntaxItemKind::FieldDeclaration(_)
                        | SyntaxItemKind::FieldReference(_)
                        | SyntaxItemKind::FieldInitializer(_) => true,
                        SyntaxItemKind::FileModule(_)
                        | SyntaxItemKind::Call(_)
                        | SyntaxItemKind::Scope(_)
                        | SyntaxItemKind::CompletionContext(_) => false,
                    }
            })
            .collect::<Vec<_>>();

        let Some(span) = best_span(items.iter().map(|item| item.span), index) else {
            return Vec::new();
        };

        items.into_iter().filter(|item| item.span == span).collect()
    }

    /// What the item at the index refers to, and whether it's a declaration or a reference.
    fn target_at(&self, index: usize) -> Option<(Target<'_>, Role)> {
        self.items_at(index)
            .into_iter()
            .find_map(|item| self.classify(&item.kind))
    }

    /// The locations of the items with the target and one of the roles, sorted by file and
    /// position and without duplicates. Items in the standard library are left out, since it has
    /// no file the editor can open.
    fn locations(&self, target: Target<'_>, roles: &[Role]) -> Vec<Location> {
        self.target_spans(target, roles)
            .into_iter()
            .filter_map(|(kind, span, _)| {
                let SourceKind::File(path) = &kind else {
                    return None;
                };

                let source = &self.tree.find(&kind)?.source;
                let range = source_range(source, span.start().into(), span.end().into());

                Some(Location::new(path_to_uri(Path::new(path))?, range))
            })
            .collect()
    }

    fn type_name(&mut self, scopes: &Scopes, ty: TypeId) -> String {
        for &scope in &scopes.0 {
            if let Some(name) = self.ctx.scope(scope).type_name(ty) {
                return name.to_string();
            }
        }

        rue_types::stringify(self.ctx.types_mut(), ty)
    }

    /// The name of a type like [`Self::type_name`], but if it isn't named by anything in scope,
    /// only its first `parts` parts are written, and the rest are shown as `...`. A type that
    /// was inferred can be far too large to write in full.
    fn bounded_type_name(&mut self, scopes: &Scopes, ty: TypeId, parts: usize) -> String {
        self.bounded_type(scopes, ty, parts).0
    }

    /// The name of a type like [`Self::bounded_type_name`], and whether any of it was left out.
    fn bounded_type(&mut self, scopes: &Scopes, ty: TypeId, parts: usize) -> (String, bool) {
        for &scope in &scopes.0 {
            if let Some(name) = self.ctx.scope(scope).type_name(ty) {
                return (name.to_string(), false);
            }
        }

        rue_types::stringify_bounded(self.ctx.types_mut(), ty, parts)
    }

    /// The name of a type along with its generic parameters, e.g. `List<T>`.
    fn declared_type_name(&mut self, scopes: &Scopes, ty: TypeId) -> String {
        let name = self.type_name(scopes, ty);

        let generics = match self.ctx.ty(ty) {
            Type::Alias(alias) => alias.generics.clone(),
            Type::Struct(ty) => ty.generics.clone(),
            _ => Vec::new(),
        };

        if generics.is_empty() || name.contains('<') {
            return name;
        }

        let generics = generics
            .into_iter()
            .map(|generic| self.type_name(scopes, generic))
            .collect::<Vec<_>>();

        format!("{name}<{}>", generics.join(", "))
    }

    /// The detail of a completion, which for functions is their signature as shown on hover.
    fn symbol_detail(&mut self, scopes: &Scopes, symbol: SymbolId, ty: TypeId) -> String {
        match self.ctx.symbol(symbol).clone() {
            Symbol::Builtin(builtin) => format!("fn{}", builtin.signatures()[0]),
            Symbol::Function(function) => self
                .function_signature(scopes, &function.vars, ty)
                .map_or_else(
                    || self.type_name(scopes, ty),
                    |signature| format!("fn{signature}"),
                ),
            _ => self.type_name(scopes, ty),
        }
    }

    fn symbol_hover_kind(&mut self, scopes: &Scopes, symbol: SymbolId) -> SymbolHoverKind {
        match self.ctx.symbol(symbol).clone() {
            Symbol::Builtin(builtin) => SymbolHoverKind::Function {
                signatures: builtin
                    .signatures()
                    .iter()
                    .map(ToString::to_string)
                    .collect(),
                inline: false,
            },
            Symbol::Function(function) => {
                let ty = self.symbol_type(scopes, symbol);

                if let Some(signature) = self.function_signature(scopes, &function.vars, ty) {
                    SymbolHoverKind::Function {
                        signatures: vec![signature],
                        inline: function.kind == FunctionKind::Inline,
                    }
                } else {
                    SymbolHoverKind::Binding {
                        type_name: self.type_name(scopes, ty),
                    }
                }
            }
            Symbol::Constant(constant) => SymbolHoverKind::Constant {
                type_name: self.type_name(scopes, self.symbol_type(scopes, symbol)),
                inline: constant.inline,
            },
            Symbol::Parameter(_) => SymbolHoverKind::Parameter {
                type_name: self.type_name(scopes, self.symbol_type(scopes, symbol)),
            },
            Symbol::Binding(_) | Symbol::Module(_) | Symbol::Unresolved => {
                SymbolHoverKind::Binding {
                    type_name: self.type_name(scopes, self.symbol_type(scopes, symbol)),
                }
            }
        }
    }

    /// Renders a function's signature, without the `fn` keyword or name, e.g. `<T>(value: T) -> T`.
    fn function_signature(
        &mut self,
        scopes: &Scopes,
        generics: &[TypeId],
        mut ty: TypeId,
    ) -> Option<String> {
        while let Type::Ref(inner) = self.ctx.ty(ty) {
            ty = *inner;
        }

        let Type::Function(function) = self.ctx.ty(ty).clone() else {
            return None;
        };

        let generics = if generics.is_empty() {
            String::new()
        } else {
            let names = generics
                .iter()
                .map(|&generic| self.type_name(scopes, generic))
                .collect::<Vec<_>>();

            format!("<{}>", names.join(", "))
        };

        let len = function.params.len();

        let params = function
            .params
            .iter()
            .enumerate()
            .map(|(i, param)| {
                let spread = if !function.nil_terminated && i == len - 1 {
                    "..."
                } else {
                    ""
                };

                format!(
                    "{spread}{}: {}",
                    param.name,
                    self.type_name(scopes, param.ty)
                )
            })
            .collect::<Vec<_>>()
            .join(", ");

        let ret = self.type_name(scopes, function.ret);

        Some(format!("{generics}({params}) -> {ret}"))
    }

    fn symbol_name(&self, scopes: &Scopes, symbol: SymbolId) -> Option<String> {
        for &scope in &scopes.0 {
            let scope = self.ctx.scope(scope);

            if let Some(name) = scope
                .symbol_name(symbol)
                .or_else(|| scope.module_name(symbol))
            {
                return Some(name.to_string());
            }
        }

        self.ctx
            .symbol(symbol)
            .name()
            .map(|token| token.text().to_string())
    }

    fn symbol_type(&self, scopes: &Scopes, symbol: SymbolId) -> TypeId {
        for &scope in &scopes.0 {
            if let Some(ty) = self.ctx.scope(scope).symbol_override_type(symbol) {
                return ty;
            }
        }

        self.ctx.symbol_type(symbol)
    }

    fn inner_type(&self, ty: TypeId) -> Option<TypeId> {
        match self.ctx.ty(ty) {
            Type::Alias(ty) => Some(ty.inner),
            _ => None,
        }
    }

    /// Whether a value or module is completed in the context, which is a module in a type (for
    /// the path to a type in it), or anything in an expression. An enum's namespace isn't
    /// completed in a type, since the enum itself is.
    fn completes_symbol(
        &self,
        context: &CompletionContext,
        symbol: SymbolId,
        is_module: bool,
    ) -> bool {
        match context {
            CompletionContext::Expression => true,
            CompletionContext::Type => is_module && !self.is_enum_namespace(symbol),
            CompletionContext::Document
            | CompletionContext::Item
            | CompletionContext::Statement
            | CompletionContext::StructFields { .. }
            | CompletionContext::ModuleExports { .. } => false,
        }
    }

    /// Whether a type is completed in the context, which is any type in a type, or a struct in an
    /// expression (for a struct initializer). A variant without fields isn't completed in an
    /// expression if its constant, which has the same name, already is.
    fn completes_type(
        &mut self,
        context: &CompletionContext,
        ty: TypeId,
        name: &str,
        symbol_names: &HashSet<(String, bool)>,
    ) -> bool {
        match context {
            CompletionContext::Type => true,
            CompletionContext::Expression => {
                let semantic = rue_types::unwrap_semantic(self.ctx.types_mut(), ty, true);

                matches!(self.ctx.ty(semantic), Type::Struct(_))
                    && !(self.ctx.enum_of(Declaration::Type(ty)).is_some()
                        && symbol_names.contains(&(name.to_string(), false)))
            }
            CompletionContext::Document
            | CompletionContext::Item
            | CompletionContext::Statement
            | CompletionContext::StructFields { .. }
            | CompletionContext::ModuleExports { .. } => false,
        }
    }

    fn is_enum_namespace(&self, symbol: SymbolId) -> bool {
        matches!(self.ctx.symbol(symbol), Symbol::Module(_))
            && self.ctx.enum_of(Declaration::Symbol(symbol)).is_some()
    }

    fn symbol_kind(&self, symbol: SymbolId) -> Option<CompletionItemKind> {
        if self.is_enum_namespace(symbol) {
            Some(CompletionItemKind::ENUM)
        } else if self.ctx.enum_of(Declaration::Symbol(symbol)).is_some() {
            Some(CompletionItemKind::ENUM_MEMBER)
        } else {
            base_symbol_kind(self.ctx.symbol(symbol))
        }
    }

    fn type_kind(&self, ty: TypeId) -> CompletionItemKind {
        if self.ctx.enum_variants(ty).is_some() {
            CompletionItemKind::ENUM
        } else if self.ctx.enum_of(Declaration::Type(ty)).is_some() {
            CompletionItemKind::ENUM_MEMBER
        } else {
            CompletionItemKind::STRUCT
        }
    }

    fn enum_hover(&mut self, scopes: &Scopes, ty: TypeId) -> EnumHoverInfo {
        let name = self.declared_type_name(scopes, ty);

        let variant_types = self.ctx.enum_variants(ty).unwrap_or_default().to_vec();
        let tree = variant_types.iter().any(|&variant| self.is_tree(variant));

        let variants = variant_types
            .into_iter()
            .filter_map(|variant| {
                let Type::Struct(ty) = self.ctx.ty(variant) else {
                    return None;
                };

                // The variant is named by its path, which ends with its own name
                let name = ty.name.as_ref()?.text();
                let name = name.rsplit("::").next().unwrap_or(name).to_string();

                Some(format!(
                    "{name}{}",
                    self.variant_declaration(scopes, variant, variant)
                ))
            })
            .collect();

        EnumHoverInfo {
            name,
            tree,
            variants,
        }
    }

    /// Whether the type is a struct (or enum variant) whose fields are in a tree.
    fn is_tree(&mut self, ty: TypeId) -> bool {
        let semantic = rue_types::unwrap_semantic(self.ctx.types_mut(), ty, true);

        matches!(self.ctx.ty(semantic), Type::Struct(ty) if ty.layout.is_tree())
    }

    fn variant_hover(&mut self, scopes: &Scopes, ty: TypeId) -> Option<VariantHoverInfo> {
        let semantic = rue_types::unwrap_semantic(self.ctx.types_mut(), ty, true);

        let Type::Struct(variant) = self.ctx.ty(semantic) else {
            return None;
        };

        let variant = variant.semantic;

        self.ctx.enum_of(Declaration::Type(variant))?;

        Some(VariantHoverInfo {
            name: self.declared_type_name(scopes, ty),
            declaration: self.variant_declaration(scopes, ty, variant),
        })
    }

    /// A variant as it's declared in its enum, after its name, such as ` = 1 { value: Bool }`.
    /// The type is the variant, or an instance of it.
    fn variant_declaration(&mut self, scopes: &Scopes, ty: TypeId, variant: TypeId) -> String {
        let discriminant = if let Some(value) = self.ctx.default_field(variant, DISCRIMINANT_FIELD)
        {
            format!(
                " = {}",
                rue_types::stringify(self.ctx.types_mut(), value.ty)
            )
        } else {
            String::new()
        };

        let Some((fields, nil_terminated)) = self
            .struct_fields(scopes, ty)
            .filter(|(fields, _)| !fields.is_empty())
        else {
            // A variant without fields that's declared with braces is written with them
            return if self.ctx.is_unit_variant(variant) {
                discriminant
            } else {
                format!("{discriminant} {{}}")
            };
        };

        let fields = field_declarations(&fields, nil_terminated).join(", ");

        format!("{discriminant} {{ {fields} }}")
    }

    fn struct_fields(
        &mut self,
        scopes: &Scopes,
        ty: TypeId,
    ) -> Option<(Vec<FieldHoverInfo>, bool)> {
        let (fields, nil_terminated) = self.struct_field_types(ty)?;

        let fields = fields
            .into_iter()
            .map(|(name, ty)| FieldHoverInfo {
                name,
                type_name: self.type_name(scopes, ty),
            })
            .collect();

        Some((fields, nil_terminated))
    }

    /// The names and types of a struct's fields, and whether it's nil terminated.
    fn struct_field_types(&mut self, ty: TypeId) -> Option<(Vec<(String, TypeId)>, bool)> {
        let semantic = rue_types::unwrap_semantic(self.ctx.types_mut(), ty, true);

        let mut fields = Vec::new();

        let Type::Struct(ty) = self.ctx.ty(semantic).clone() else {
            return None;
        };

        let types = rue_types::extract_field_types(self.ctx.types_mut(), &ty);
        let never = self.ctx.builtins().types.never;

        for (name, field_type) in ty.fields.iter().zip(types) {
            // The discriminant of an enum variant isn't a field that can be named
            if name == DISCRIMINANT_FIELD {
                continue;
            }

            fields.push((name.clone(), field_type.unwrap_or(never)));
        }

        Some((fields, ty.nil_terminated))
    }
}

/// The struct that declares the fields of a type that a field is used through: the struct itself
/// for an instance of it, or for a union of instances of it (such as narrowed copies).
fn field_owner(ctx: &mut Compiler, container: TypeId) -> Option<TypeId> {
    let semantic = rue_types::unwrap_semantic(ctx.types_mut(), container, true);

    match ctx.ty(semantic) {
        Type::Struct(ty) => Some(ty.semantic),
        Type::Union(_) => rue_types::extract_structs(ctx.types_mut(), semantic)?
            .first()
            .map(|ty| ty.semantic),
        _ => None,
    }
}

/// The span that a query at the index is about, out of the spans that contain it. Names are always
/// separated by at least one character, so today every span that contains the index is the same
/// one. The choice is still made deterministic in case that changes: the narrowest span wins, and
/// since the end of a span counts as being inside it so that the cursor can be right after a name,
/// a span the cursor is strictly inside of wins over one that ends at the cursor. Ties go to the
/// first span.
fn best_span(spans: impl Iterator<Item = TextRange>, index: usize) -> Option<TextRange> {
    spans.min_by_key(|span| (usize::from(span.end()) == index, span.len()))
}

/// The scope that contains the index and no other scope that does: the narrowest one, and of
/// those with the same span, the first.
fn innermost_scope<T>(scopes: impl Iterator<Item = (TextRange, T)>, index: usize) -> Option<T> {
    scopes
        .filter(|(span, _)| contains(*span, index))
        .min_by_key(|(span, _)| span.len())
        .map(|(_, scope)| scope)
}

fn contains(range: TextRange, index: usize) -> bool {
    range.contains_inclusive(TextSize::from(index as u32))
}

fn fuzzy_match(query: &str, candidate: &str) -> Option<u32> {
    if query.is_empty() {
        return Some(0);
    }

    let query = query.to_lowercase();
    let candidate = candidate.to_lowercase();

    // Exact prefix match gets highest score
    if candidate.starts_with(&query) {
        return Some(1000);
    }

    // Positions are counted in characters, since lowercasing can change the length of the text in
    // bytes, and identifiers that aren't ASCII would otherwise be sliced inside a character
    let candidate = candidate.chars().collect::<Vec<_>>();

    // Check if all query chars appear in order in the candidate
    let mut last_matched_pos = 0;
    let mut consecutive_matches = 0;
    let mut total_matches = 0;

    for query_char in query.chars() {
        // Look for the next query char in remaining candidate chars
        let i = candidate[last_matched_pos..]
            .iter()
            .position(|&candidate_char| candidate_char == query_char)?;

        // Check if this match is consecutive with the last match
        if i == 0 {
            consecutive_matches += 1;
        } else {
            consecutive_matches = 1;
        }

        total_matches += 1;
        last_matched_pos += i + 1;
    }

    // Calculate score based on:
    // - Number of consecutive matches (higher is better)
    // - Total matches relative to candidate length (higher ratio is better)
    // - Position of first match (earlier is better)
    let consecutive_score = u32::try_from(consecutive_matches).unwrap_or(0) * 10;
    let match_ratio =
        f64::from(total_matches) / f64::from(u32::try_from(candidate.len()).unwrap_or(1)) * 100.0;
    let match_ratio_score = u32::try_from(match_ratio.round() as i64).unwrap_or(0);
    let position_score = 100u32.saturating_sub(u32::try_from(last_matched_pos).unwrap_or(100));

    Some(consecutive_score + match_ratio_score + position_score)
}

fn create_completion_item(
    name: String,
    kind: Option<CompletionItemKind>,
    ty: Option<String>,
) -> CompletionItem {
    CompletionItem {
        label: name,
        kind,
        label_details: Some(CompletionItemLabelDetails {
            detail: ty.map(|ty| format!(" {ty}")),
            description: None,
        }),
        ..Default::default()
    }
}

/// The completion item with its documentation.
fn documented(item: CompletionItem, documentation: Option<String>) -> CompletionItem {
    CompletionItem {
        documentation: documentation.map(markdown),
        ..item
    }
}

/// Documentation, which is Markdown.
pub(crate) fn markdown(value: String) -> Documentation {
    Documentation::MarkupContent(MarkupContent {
        kind: MarkupKind::Markdown,
        value,
    })
}

fn base_symbol_kind(symbol: &Symbol) -> Option<CompletionItemKind> {
    match symbol {
        Symbol::Binding(_) => Some(CompletionItemKind::VARIABLE),
        Symbol::Constant(_) => Some(CompletionItemKind::CONSTANT),
        Symbol::Function(_) => Some(CompletionItemKind::FUNCTION),
        Symbol::Parameter(_) => Some(CompletionItemKind::VARIABLE),
        Symbol::Module(_) => Some(CompletionItemKind::MODULE),
        Symbol::Builtin(_) => Some(CompletionItemKind::FUNCTION),
        Symbol::Unresolved => None,
    }
}

/// A value or module completion, with whether it's a module. Values and modules are both
/// symbols, but are in different namespaces, so a value and a module can have the same name.
fn symbol_item(name: String, item: Item) -> Option<(String, SymbolId, bool)> {
    match item {
        Item::Value(symbol) => Some((name, symbol, false)),
        Item::Module(module) => Some((name, module, true)),
        Item::Type(_) => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::tests::TestProject;

    #[test]
    fn test_fuzzy_match() {
        assert_eq!(fuzzy_match("", "anything"), Some(0));
        assert_eq!(fuzzy_match("val", "value"), Some(1000));
        assert_eq!(fuzzy_match("VAL", "value"), Some(1000));
        assert_eq!(fuzzy_match("xyz", "value"), None);
        assert_eq!(fuzzy_match("lav", "value"), None);

        // Consecutive matches near the start of a short candidate score higher.
        let close = fuzzy_match("ab", "xab").unwrap();
        let far = fuzzy_match("ab", "x_long_name_a_b").unwrap();
        assert!(close > far);
        assert!(close < 1000);
    }

    fn span(start: u32, end: u32) -> TextRange {
        TextRange::new(start.into(), end.into())
    }

    #[test]
    fn test_best_span() {
        assert_eq!(best_span(std::iter::empty(), 0), None);

        // The narrowest span wins, whichever order they're in
        let outer = span(0, 10);
        let inner = span(2, 5);
        assert_eq!(best_span([outer, inner].into_iter(), 3), Some(inner));
        assert_eq!(best_span([inner, outer].into_iter(), 3), Some(inner));

        // A span that starts at the cursor wins over one that ends there, even if it's wider
        let before = span(0, 3);
        let after = span(3, 10);
        assert_eq!(best_span([before, after].into_iter(), 3), Some(after));
        assert_eq!(best_span([after, before].into_iter(), 3), Some(after));

        // A span that ends at the cursor is used if it's the only one
        assert_eq!(best_span([before].into_iter(), 3), Some(before));

        // Ties go to the first span
        let other = span(1, 4);
        assert_eq!(best_span([before, other].into_iter(), 2), Some(before));
    }

    #[test]
    fn test_duplicate_items() {
        // Each item is only shown once, even if it's in the syntax map more than once
        let project = TestProject::new(&[(
            "main.rue",
            "struct Point {\n    x: Int,\n}\n\nfn main(point: Point) -> Int {\n    point.$0x + point.x\n}\n",
        )]);

        let (uri, position) = project.cursor();

        // The compile is only reachable from the worker thread, so the queries run there and the
        // results are checked here
        let (before, duplicated, widened) = project
            .backend()
            .worker
            .run(None, move |state| {
                let cache = state.cache(&uri, None).unwrap();
                let index = cache.position(position);

                let query = |cache: &mut Cache| {
                    let scopes = cache.scopes(index);
                    (
                        cache.hover(&scopes, index),
                        cache.definitions(index),
                        cache.references(index, true),
                    )
                };

                let before = query(cache);

                for item in cache.syntax_map.items().cloned().collect::<Vec<_>>() {
                    cache.syntax_map.add_item(item);
                }

                let duplicated = query(cache);

                // An item with a wider span around the cursor is ignored in favour of the field
                let mut wider = cache
                    .syntax_map
                    .items()
                    .find(|item| matches!(item.kind, SyntaxItemKind::TypeDeclaration(_)))
                    .unwrap()
                    .clone();
                wider.span = TextRange::new(0.into(), u32::try_from(index + 5).unwrap().into());
                cache.syntax_map.add_item(wider);

                (before, duplicated, query(cache))
            })
            .blocking_recv()
            .unwrap()
            .unwrap();

        assert_eq!(before.0.len(), 1);
        assert_eq!(before.1.len(), 1);
        assert_eq!(before.2.len(), 3);
        assert_eq!(duplicated, before);
        assert_eq!(widened, before);
    }

    #[test]
    fn test_rename_with_duplicate_items() {
        // Each place is only edited once, even if it's in the syntax map more than once
        let project = TestProject::new(&[(
            "main.rue",
            "struct Point {\n    x: Int,\n}\n\nfn main(point: Point) -> Int {\n    point.$0x + point.x\n}\n",
        )]);

        let (uri, position) = project.cursor();

        let (before, duplicated) = project
            .backend()
            .worker
            .run(None, move |state| {
                let cache = state.cache(&uri, None).unwrap();
                let index = cache.position(position);

                let before = cache.rename(index, "left");

                for item in cache.syntax_map.items().cloned().collect::<Vec<_>>() {
                    cache.syntax_map.add_item(item);
                }

                (before, cache.rename(index, "left"))
            })
            .blocking_recv()
            .unwrap()
            .unwrap();

        let edits = before.clone().unwrap().unwrap().edits;
        assert_eq!(edits.values().map(Vec::len).sum::<usize>(), 3);
        assert_eq!(duplicated, before);
    }

    #[test]
    fn test_queries_do_not_add_up() {
        let project = TestProject::new(&[(
            "main.rue",
            "struct Point {\n    x: Int,\n}\n\nfn main(point: Point) -> Int {\n    point.$0x + point.x\n}\n",
        )]);

        let (uri, position) = project.cursor();

        project
            .backend()
            .worker
            .run(None, move |state| {
                let compiled = state.cache(&uri, None).unwrap().ctx.types().len();

                for _ in 0..3 {
                    let cache = state.cache(&uri, None).unwrap();

                    // What the last query made is gone
                    assert_eq!(cache.ctx.types().len(), compiled);

                    let index = cache.position(position);
                    let scopes = cache.scopes(index);
                    assert_eq!(cache.hover(&scopes, index).len(), 1);
                    assert!(!cache.completions(&scopes, index).items.is_empty());
                    assert!(cache.ctx.types().len() > compiled);
                }
            })
            .blocking_recv()
            .unwrap()
            .unwrap();
    }

    #[test]
    fn test_fuzzy_match_non_ascii() {
        // Matches after a multi-byte character used to slice the candidate inside a character.
        assert!(fuzzy_match("\u{e9}b", "x\u{e9}b").is_some());
        assert!(fuzzy_match("\u{1F600}b", "a\u{1F600}xb").is_some());
        assert_eq!(fuzzy_match("\u{e9}", "\u{c9}t\u{e9}"), Some(1000));
        assert_eq!(fuzzy_match("b\u{e9}", "abc"), None);

        // `İ` lowercases to two characters, which changes the length of the candidate.
        assert!(fuzzy_match("ix", "\u{130}ax").is_some());

        // The score counts characters rather than bytes, so it's the same as for ASCII.
        assert_eq!(fuzzy_match("ab", "x\u{e9}ab"), fuzzy_match("ab", "xeab"));
    }
}
