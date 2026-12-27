//! Renaming a declaration and everything that refers to it.
//!
//! The places to change are the items of the compile that are about the same thing as the one at
//! the cursor, like finding references. A rename is refused rather than guessed at: the name has to
//! be declared in the project's files, the new name has to be a valid one, and it can't be a name
//! that's already used where it would change what any name refers to.
//!
//! Code with errors can have names that the compile has no items for, since the compiler couldn't
//! tell what they refer to. Those can't be renamed along with the rest, so a rename is refused if
//! one of them could be about the same thing.

use std::cell::LazyCell;
use std::collections::{HashMap, HashSet};
use std::ops::Range;
use std::path::{Component, Path, PathBuf};

use indexmap::IndexMap;
use rowan::{NodeOrToken, TextRange, TextSize};
use rue_ast::{
    AstEnumItem, AstFunctionItem, AstGenericParameters, AstImportPath, AstImportPathSegment,
    AstItem, AstNode, AstPathSegment, AstStructFieldBinding, AstStructInitializerField, AstType,
};
use rue_compiler::{File, FileTree};
use rue_diagnostic::SourceKind;
use rue_hir::{Declaration, ImportId, Item, Items, Namespace, Scope, ScopeId, Symbol, SymbolId};
use rue_lexer::{Lexer, TokenKind, string_value};
use rue_parser::{SyntaxKind, SyntaxToken};
use rue_types::{Type, TypeId};
use tower_lsp_server::ls_types::TextEdit;

use super::{Cache, Role, SyntaxItemKind, Target};
use crate::paths::file_name;
use crate::position::source_range;

/// A name that can be renamed.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Renamable {
    pub range: tower_lsp_server::ls_types::Range,
    pub name: String,
}

/// The changes that rename something.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Rename {
    /// The edits to each file, in the order they appear in it.
    pub edits: IndexMap<SourceKind, Vec<TextEdit>>,
    /// The file or directory to rename, if a module that's one of them was renamed.
    pub moved: Option<Moved>,
}

/// A file or directory that's a module, which is renamed along with the module.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Moved {
    pub from: PathBuf,
    pub to: PathBuf,
}

/// A place that names what's being renamed.
struct Site<'a> {
    file: &'a File,
    role: Role,
    token: SyntaxToken,
}

/// What's being renamed, and every place that names it.
struct Plan<'a> {
    target: Target<'a>,
    name: String,
    span: TextRange,
    sites: Vec<Site<'a>>,
    files: Vec<&'a File>,
    module: Option<ModulePath>,
    resolved: Resolved<'a>,
}

/// A module that's a file or a directory.
struct ModulePath {
    /// The names of the directories it's in, from the one the project is compiled from, and of
    /// the file or directory that it is.
    entries: Vec<String>,
    /// The path of the file that was compiled as the module, if it's a file.
    file: Option<PathBuf>,
    /// The module of the directory it's in, unless it's the directory or file that the project
    /// is compiled from.
    parent: Option<SymbolId>,
}

impl Cache {
    /// The name at the index, if it can be renamed. There's an error if it names something that
    /// can't be, and nothing if it isn't a name.
    pub fn prepare_rename(&self, index: usize) -> Result<Option<Renamable>, String> {
        Ok(self.plan(index)?.map(|plan| Renamable {
            range: source_range(
                &self.source,
                plan.span.start().into(),
                plan.span.end().into(),
            ),
            name: plan.name,
        }))
    }

    /// The changes that rename what's at the index.
    pub fn rename(&self, index: usize, new_name: &str) -> Result<Option<Rename>, String> {
        let Some(plan) = self.plan(index)? else {
            return Ok(None);
        };

        check_name(new_name)?;

        if new_name == plan.name {
            return Ok(Some(Rename::default()));
        }

        self.check_conflicts(&plan, new_name)?;

        let mut replacements = IndexMap::<&SourceKind, (&File, Vec<(TextRange, String)>)>::new();

        for site in &plan.sites {
            let replacement = match (shorthand_field(&site.token), plan.target) {
                // The binding that the shorthand declares or uses keeps its name
                (true, Target::Field(..)) => format!("{new_name}: {}", plan.name),
                (true, Target::Symbol(_) | Target::Type(_)) => {
                    format!("{}: {new_name}", plan.name)
                }
                (false, _) => new_name.to_string(),
            };

            replacements
                .entry(&site.file.source.kind)
                .or_insert_with(|| (site.file, Vec::new()))
                .1
                .push((site.token.text_range(), replacement));
        }

        let mut edits = IndexMap::new();

        for (kind, (file, mut replacements)) in replacements {
            // The same place can be recorded more than once, such as when code is compiled for
            // each place it's used
            replacements.sort_by_key(|(span, _)| (span.start(), span.end()));
            replacements.dedup();

            edits.insert(
                kind.clone(),
                replacements
                    .into_iter()
                    .map(|(span, replacement)| {
                        TextEdit::new(
                            source_range(&file.source, span.start().into(), span.end().into()),
                            replacement,
                        )
                    })
                    .collect(),
            );
        }

        let moved = match &plan.module {
            Some(module) => Some(self.moved(module, &plan.name, new_name)?),
            None => None,
        };

        Ok(Some(Rename { edits, moved }))
    }

    /// The file or directory to rename along with the module that it is.
    fn moved(&self, module: &ModulePath, name: &str, new_name: &str) -> Result<Moved, String> {
        let from = &self.entry_path(module, name)?;

        // A symbolic link elsewhere in the project that leads to it, or to something in it,
        // would be left leading nowhere
        if let Some(root) = &self.root {
            let mut files = Vec::new();
            file_entries(&self.tree, &mut PathBuf::new(), &mut files);

            for (entries, file) in files {
                if let SourceKind::File(path) = &file.source.kind
                    && Path::new(path).starts_with(from)
                    && !root.join(&entries).starts_with(from)
                {
                    return Err(format!(
                        "`{name}` can't be renamed, since the symbolic link at `{}` leads to it",
                        entries.display()
                    ));
                }
            }
        }

        let directory = module.file.is_none();

        let to = from.with_file_name(match from.extension() {
            Some(extension) if !directory => {
                format!("{new_name}.{}", extension.to_string_lossy())
            }
            _ => new_name.to_string(),
        });

        // A name that only differs in case is the same file on some file systems
        if to.exists() && to.canonicalize().ok() != from.canonicalize().ok() {
            return Err(format!("`{}` already exists", file_name(&to)));
        }

        // An external function's file is found from the directory of the file it's declared in,
        // one part of its path at a time. A path that stays in the directory that's renamed, or
        // only leaves it, still leads to its file
        if directory {
            for file in self.tree.all_files() {
                let SourceKind::File(path) = &file.source.kind else {
                    continue;
                };

                let Some(directory) = Path::new(path).parent() else {
                    continue;
                };

                for external in file
                    .document
                    .syntax()
                    .descendants()
                    .filter_map(AstFunctionItem::cast)
                    .filter_map(|function| function.source_path())
                {
                    // The compiler follows the path on the file system, where a part can be a
                    // symbolic link or another spelling of a name, so each step is followed
                    // there too. The path breaks if a step goes into the directory
                    let mut current = directory.to_path_buf();

                    let enters =
                        Path::new(&string_value(external.text()))
                            .components()
                            .any(|component| {
                                let inside = current.starts_with(from);

                                match component {
                                    Component::ParentDir => {
                                        current.pop();
                                    }
                                    Component::Normal(part) => current.push(part),
                                    Component::Prefix(_)
                                    | Component::RootDir
                                    | Component::CurDir => {}
                                }

                                if let Ok(followed) = current.canonicalize() {
                                    current = followed;
                                }

                                !inside && current.starts_with(from)
                            });

                    if enters {
                        return Err(format!(
                            "`{name}` can't be renamed, since the path of the external function \
                            at {} leads into it",
                            self.place(file, external.text_range().start())
                        ));
                    }
                }
            }
        }

        Ok(Moved {
            from: from.clone(),
            to,
        })
    }

    /// Where the file or directory that a module is is on disk, which is found from the
    /// directory that the project is compiled from, one entry at a time. The paths of the
    /// compiled files are where their symbolic links lead, which isn't where the project has
    /// them, so an entry that's a link can't be renamed, and neither can anything in it.
    fn entry_path(&self, module: &ModulePath, name: &str) -> Result<PathBuf, String> {
        let missing = || format!("`{name}` isn't where it was when the project was compiled");

        let mut path = self.root.clone().ok_or_else(missing)?;

        for entry in &module.entries {
            path.push(entry);

            if path.is_symlink() {
                return Err(format!(
                    "`{name}` is reached through a symbolic link, so it can't be renamed"
                ));
            }
        }

        let found = match &module.file {
            Some(file) => path.canonicalize().is_ok_and(|path| path == *file),
            None => path.is_dir(),
        };

        if found { Ok(path) } else { Err(missing()) }
    }

    /// A place in a file as it's shown in a message: in the directory that the project is
    /// compiled from, or if it isn't compiled from one, next to the file that the query is about.
    fn place(&self, file: &File, offset: TextSize) -> String {
        let directory = match (&self.root, &self.source.kind) {
            (Some(root), _) => root.as_path(),
            (None, SourceKind::File(path)) => Path::new(path).parent().unwrap_or(Path::new("")),
            (None, SourceKind::Std(_)) => Path::new(""),
        };

        format!(
            "{}:{}",
            file.source.kind.display(directory),
            file.source.line_col(offset.into())
        )
    }

    fn plan(&self, index: usize) -> Result<Option<Plan<'_>>, String> {
        let Some((target, span)) = self
            .items_at(index)
            .into_iter()
            .find_map(|item| Some((self.classify(&item.kind)?.0, item.span)))
        else {
            return Ok(None);
        };

        let Some(name) = self.source.text.get(Range::<usize>::from(span)) else {
            return Ok(None);
        };

        // `super` and `project` refer to a module without naming it
        if !is_identifier(name) {
            return Err(format!("`{name}` is a keyword, so it can't be renamed"));
        }

        let mut sites = Vec::new();
        let mut declared = false;

        for item in self.syntax_map.items() {
            let Some((_, role)) = self
                .classify(&item.kind)
                .filter(|(other, _)| *other == target)
            else {
                continue;
            };

            let Some(file) = self.tree.find(&item.source_kind) else {
                return Err(format!(
                    "`{name}` is part of the standard library, so it can't be renamed"
                ));
            };

            // A file that's a module is renamed itself, rather than a name in it
            if role == Role::FileModule {
                continue;
            }

            // Only the places that are written with the name are changed, which leaves out a
            // `super` or `project` that refers to a module
            let Some(token) = name_token(file, item.span, name) else {
                continue;
            };

            declared |= role == Role::Declaration;

            sites.push(Site { file, role, token });
        }

        // A file that's in the project more than once, through a symbolic link, is compiled as
        // a module for each, and only one of them has the name that's renamed
        let files = self.tree.all_files();

        if sites.iter().any(|site| {
            files
                .iter()
                .filter(|file| file.source.kind == site.file.source.kind)
                .count()
                > 1
        }) {
            return Err(format!(
                "`{name}` is used in a file that's in the project more than once, through a \
                symbolic link, so it can't be renamed"
            ));
        }

        let module = match target {
            Target::Symbol(symbol) if matches!(self.ctx.symbol(symbol), Symbol::Module(_)) => {
                module_path(&self.tree, symbol, None, &mut Vec::new())
            }
            _ => None,
        };

        // The project is compiled from its directory or file, and built from the `main` file in
        // its directory
        if let Some(module) = &module
            && (module.parent.is_none()
                || (module.parent == Some(self.tree.module())
                    && module.file.is_some()
                    && name == "main"))
        {
            return Err(format!(
                "`{name}` is the project's entrypoint, so it can't be renamed"
            ));
        }

        if !declared && module.is_none() {
            return Err(format!(
                "`{name}` isn't declared in the project, so it can't be renamed"
            ));
        }

        let plan = Plan {
            target,
            name: name.to_string(),
            span,
            sites,
            files,
            module,
            resolved: Resolved::new(self),
        };

        if let Some((file, offset)) = self.unresolved_use(&plan) {
            return Err(format!(
                "`{name}` can't be renamed until the errors around {} are fixed, since it might also be \
                used there",
                self.place(file, offset)
            ));
        }

        Ok(Some(plan))
    }

    /// The first place with the name that the compiler didn't resolve, but that could be about
    /// what's being renamed.
    fn unresolved_use<'a>(&self, plan: &Plan<'a>) -> Option<(&'a File, TextSize)> {
        let name = plan.name.as_str();

        // Nothing but the module that a name is in can be named after its path, so a path that
        // the compiler gave up on can only lead to something that's declared in a module
        let in_module = plan.module.is_some()
            || plan
                .sites
                .iter()
                .filter(|site| site.role == Role::Declaration)
                .filter_map(|site| site.token.parent())
                .any(|parent| {
                    parent.kind() == SyntaxKind::EnumVariant
                        || AstItem::cast(parent).and_then(|item| item.name()).is_some()
                });

        let namespaces = self.namespaces(plan.target);
        let files = &plan.files;

        // A glob import that couldn't be resolved might have been what a name is found through,
        // even in another file, whose names can be exported again
        let globs = LazyCell::new(|| {
            in_module
                && files
                    .iter()
                    .any(|file| plan.resolved.has_unresolved_glob(file))
        });

        files.iter().find_map(|&file| {
            plan.resolved
                .unresolved_uses(file, name)
                .find(|(token, possible)| {
                    if let Target::Field(..) = plan.target {
                        return possible.field;
                    }

                    let Some(lookup) = possible.name else {
                        return false;
                    };

                    match lookup {
                        Lookup::Scopes => {}
                        Lookup::Path => return in_module,
                        Lookup::Unknown => {
                            return in_module
                                || plan
                                    .sites
                                    .iter()
                                    .any(|site| site.file.source.kind == file.source.kind);
                        }
                    }

                    // A generic can hide the type of an enum without hiding its module.
                    let scope = plan.resolved.innermost(file, token.text_range());
                    let matches_target = |namespace| {
                        let binding = self.ctx.resolve_item_in(scope?, namespace, name)?;
                        Some(self.could_refer_to(binding, plan.target))
                    };
                    if let Some(matches) = preferred_namespace(token).and_then(matches_target) {
                        return matches;
                    }

                    let mut found = false;
                    for matches in namespaces.iter().copied().filter_map(matches_target) {
                        if matches {
                            return true;
                        }
                        found = true;
                    }
                    !found && *globs
                })
                .map(|(token, _)| (file, token.text_range().start()))
        })
    }

    /// Whether a type has a field, which it may not in code with errors, though the field is still
    /// recorded.
    fn has_field(&self, owner: TypeId, name: &str, kind: &SyntaxItemKind) -> bool {
        match self.ctx.ty(owner) {
            Type::Struct(ty) => ty.fields.contains(name),
            Type::Unresolved => false,
            // Even a failed binding records a field reference, but with an unresolved type.
            // A built-in field such as `first` only counts if the compiler found it.
            _ => {
                matches!(kind, SyntaxItemKind::FieldReference(field) if !matches!(self.ctx.ty(field.ty), Type::Unresolved))
            }
        }
    }

    /// Checks that renaming wouldn't declare a name twice, or change what a name refers to.
    fn check_conflicts(&self, plan: &Plan<'_>, new_name: &str) -> Result<(), String> {
        let old_name = plan.name.as_str();

        if let Target::Field(owner, _) = plan.target {
            if let Type::Struct(ty) = self.ctx.ty(owner)
                && ty.fields.contains(new_name)
            {
                return Err(format!("There's already a field named `{new_name}`"));
            }

            // Fields aren't looked up in scopes
            return Ok(());
        }

        // The other enum variants are declared next to the name, in a scope of their own that's
        // only found from here. The other generic parameters are found by the scopes below too,
        // and are only checked here to say what's in the way
        for site in plan
            .sites
            .iter()
            .filter(|site| site.role == Role::Declaration)
        {
            let Some(parent) = site.token.parent() else {
                continue;
            };

            if AstGenericParameters::cast(parent.clone())
                .is_some_and(|generics| generics.names().any(|name| name.text() == new_name))
            {
                return Err(format!(
                    "There's already a generic parameter named `{new_name}`"
                ));
            }

            if parent.kind() == SyntaxKind::EnumVariant
                && parent
                    .parent()
                    .and_then(AstEnumItem::cast)
                    .is_some_and(|item| {
                        item.variants()
                            .filter_map(|variant| variant.name())
                            .any(|name| name.text() == new_name)
                    })
            {
                return Err(format!("There's already a variant named `{new_name}`"));
            }
        }

        let namespaces = self.namespaces(plan.target);

        let has_old = |scope: &Scope| self.has_target(scope, &namespaces, old_name, plan.target);

        let has_new =
            |scope: &Scope, namespaces: &[Namespace]| has_name(scope, namespaces, new_name);

        // The scopes that the name is declared in or imported into can't have the new name too
        let mut scopes = plan
            .resolved
            .scopes
            .values()
            .flatten()
            .map(|&(_, id)| id)
            .collect::<HashSet<_>>();

        // A directory has no file that its scope would be recorded for
        if let Some(parent) = plan.module.as_ref().and_then(|module| module.parent) {
            scopes.insert(self.ctx.module(parent).scope);
        }

        if scopes.iter().any(|&scope| {
            let scope = self.ctx.scope(scope);
            has_old(scope) && has_new(scope, &namespaces)
        }) {
            return Err(format!(
                "`{new_name}` is already used in a scope that has `{old_name}`"
            ));
        }

        let conflict = |file: &File, span: TextRange| {
            format!(
                "Renaming `{old_name}` to `{new_name}` would change what `{new_name}` refers to \
                at {}",
                self.place(file, span.start())
            )
        };

        // A reference that's looked up by its name alone finds the innermost declaration with
        // that name, which has to stay the one that's renamed
        for site in &plan.sites {
            if site.role != Role::Reference || !is_unqualified(&site.token) {
                continue;
            }

            let scopes = plan
                .resolved
                .scopes(self, site.file, site.token.text_range());

            let declared = scopes
                .iter()
                .position(|&scope| has_old(self.ctx.scope(scope)))
                .map_or(scopes.len(), |depth| depth + 1);

            if scopes[..declared]
                .iter()
                .any(|&scope| has_new(self.ctx.scope(scope), &namespaces))
            {
                return Err(conflict(site.file, site.token.text_range()));
            }
        }

        let imported = self.glob_bindings(plan, new_name, &namespaces, &scopes);

        // A file's own module takes precedence over its sibling files in a path like
        // super::utils::number(), including when a skipped use goes through a named import.
        let mut hidden = HashMap::new();
        if namespaces.contains(&Namespace::Module) {
            for file in &plan.files {
                let scope = self.ctx.module(file.module).scope;
                let Some((sibling, _)) = self.ctx.sibling_item(scope, Namespace::Module, new_name)
                else {
                    continue;
                };
                let local = self.ctx.scope(scope);
                if local.module(new_name).is_none()
                    && (self.has_target(local, &[Namespace::Module], old_name, plan.target)
                        || imported.contains_key(&(scope, Namespace::Module)))
                {
                    hidden.insert(scope, sibling);
                }
            }
        }
        let hides_sibling = |file: &File, token: &SyntaxToken| {
            let Some(&sibling) = hidden.get(&self.ctx.module(file.module).scope) else {
                return false;
            };
            through_file_scope(token)
                || (is_unqualified(token)
                    && plan
                        .resolved
                        .innermost(file, token.text_range())
                        .and_then(|scope| {
                            self.ctx.resolve_item_in(scope, Namespace::Module, new_name)
                        })
                        .is_some_and(|(item, import)| {
                            item == sibling
                                && import.is_none_or(|id| {
                                    let import = self.ctx.import(id);
                                    import.from_parent
                                        && import.path.is_empty()
                                        && matches!(import.items, Items::All(_))
                                        && hidden.contains_key(&import.base_scope)
                                })
                        }))
        };

        // And a reference to something else with the new name has to keep finding it, rather than
        // what's renamed
        for item in self.syntax_map.items() {
            let Some((other, Role::Reference)) = self.classify(&item.kind) else {
                continue;
            };

            if other == plan.target {
                continue;
            }

            let shared = self
                .namespaces(other)
                .into_iter()
                .filter(|namespace| namespaces.contains(namespace))
                .collect::<Vec<_>>();

            if shared.is_empty() {
                continue;
            }

            let Some(file) = self.tree.find(&item.source_kind) else {
                continue;
            };

            let Some(token) = name_token(file, item.span, new_name) else {
                continue;
            };
            if shared.contains(&Namespace::Module) && hides_sibling(file, &token) {
                return Err(conflict(file, item.span));
            }
            if !is_unqualified(&token) {
                continue;
            }

            let scopes = plan.resolved.scopes(self, file, item.span);

            let Some(renamed) = scopes.iter().position(|&scope| {
                has_old(self.ctx.scope(scope))
                    || shared.iter().any(|&ns| imported.contains_key(&(scope, ns)))
            }) else {
                continue;
            };

            let found = scopes
                .iter()
                .position(|&scope| has_new(self.ctx.scope(scope), &shared));

            if found.is_none_or(|found| renamed <= found) {
                return Err(conflict(file, item.span));
            }
        }

        // The same goes for one that the compiler didn't resolve, if it could find something. If
        // it can't, giving a declaration the name it uses may well be how the error is fixed
        for &file in &plan.files {
            for (token, possible) in plan.resolved.unresolved_uses(file, new_name) {
                if possible.name == Some(Lookup::Path) && hides_sibling(file, &token) {
                    return Err(conflict(file, token.text_range()));
                }
                if !matches!(possible.name, Some(Lookup::Scopes | Lookup::Unknown)) {
                    continue;
                }

                let span = token.text_range();
                // An extra closing brace may have put a skipped token outside the scope it
                // belongs to. Check what the new name could hide inside that scope too.
                if possible.name == Some(Lookup::Unknown)
                    && plan.resolved.file_scopes(file).any(|(_, id)| {
                        has_old(self.ctx.scope(id))
                            && self
                                .scope_chain(Some(id))
                                .0
                                .iter()
                                .any(|&parent| has_new(self.ctx.scope(parent), &namespaces))
                    })
                {
                    return Err(format!(
                        "Renaming `{old_name}` to `{new_name}` might change what `{new_name}` refers to \
                        at {}. Fix the syntax error first",
                        self.place(file, span.start())
                    ));
                }
                let scopes = plan.resolved.scopes(self, file, span);

                // A nearer generic type doesn't hide a module of the same name. When the path
                // resolves in its preferred namespace, only a rename there can affect it.
                let preferred = preferred_namespace(&token).filter(|&namespace| {
                    scopes
                        .iter()
                        .any(|&scope| self.ctx.scope(scope).item(namespace, new_name).is_some())
                });
                if namespaces.iter().any(|&namespace| {
                    if preferred.is_some_and(|other| other != namespace) {
                        return false;
                    }
                    if namespace == Namespace::Module && hides_sibling(file, &token) {
                        return true;
                    }
                    let renamed = scopes.iter().position(|&scope| {
                        self.has_target(self.ctx.scope(scope), &[namespace], old_name, plan.target)
                            || imported.contains_key(&(scope, namespace))
                    });
                    let found = scopes.iter().position(|&scope| {
                        self.ctx.scope(scope).item(namespace, new_name).is_some()
                    });
                    matches!((renamed, found), (Some(renamed), Some(found)) if renamed <= found)
                }) {
                    return Err(conflict(file, span));
                }
            }
        }

        // A private glob that nobody uses can share a name with another glob.
        let used = |id: ImportId, item: Item, file: &File| {
            self.ctx
                .import_uses(id)
                .any(|(decl, _)| decl == item.into())
                || plan
                    .resolved
                    .unresolved_uses(file, new_name)
                    .any(|(_, possible)| possible.name.is_some())
        };

        // A parent glob can pass a sibling on through further imports or qualified
        // paths, even if a local declaration shadows the old spelling. Check the first
        // affected binding, where all those paths still have the same source.
        if !hidden.is_empty() {
            for id in self.ctx.relevant_imports() {
                let import = self.ctx.import(id);
                let Items::All(star) = &import.items else {
                    continue;
                };
                let Some(&sibling) = hidden.get(&import.base_scope) else {
                    continue;
                };
                if !import.from_parent
                    || !import.path.is_empty()
                    || !import
                        .declarations
                        .iter()
                        .any(|(name, decl)| name == new_name && *decl == sibling.into())
                {
                    continue;
                }
                let Some(file) = self.tree.find(&import.source.kind) else {
                    continue;
                };
                if (import.exported || used(id, sibling, file))
                    && let Some(location) = star.srcloc()
                {
                    return Err(format!(
                        "Renaming `{old_name}` to `{new_name}` could hide the sibling module imported at {}",
                        self.place(file, location.span.start.try_into().unwrap())
                    ));
                }
            }
        }

        // A qualified path can use a glob binding without looking up its name in
        // the scopes around the use. Check for ambiguity where the globs meet.
        let collision = imported
            .iter()
            .filter_map(|(&(id, ns), &exported)| {
                let scope = self.ctx.scope(id);
                let (item, via) = scope.item_with_import(ns, new_name)?;
                if self.ctx.is_error_item(item)
                    || self.declaration_target(item.into()) == plan.target
                {
                    return None;
                }
                let via = via?;
                let file = self.tree.find(&self.ctx.import(via).source.kind)?;
                // Several globs can bring in the same item. Any one may export it.
                (exported || scope.is_item_exported(item) || used(via, item, file)).then_some(via)
            })
            .min_by_key(ImportId::index);
        if let Some(id) = collision {
            let import = self.ctx.import(id);
            if let Items::All(star) = &import.items
                && let Some(location) = star.srcloc()
                && let Some(file) = self.tree.find(&import.source.kind)
            {
                return Err(format!(
                    "Renaming `{old_name}` to `{new_name}` could make `{new_name}` ambiguous through the glob import at {}",
                    self.place(file, location.span.start.try_into().unwrap())
                ));
            }
        }

        Ok(())
    }

    /// A declaration can shadow the old spelling in a glob import without shadowing
    /// the new one. Follow the new name through imports, tracking its visibility.
    fn glob_bindings(
        &self,
        plan: &Plan<'_>,
        new_name: &str,
        namespaces: &[Namespace],
        scopes: &HashSet<ScopeId>,
    ) -> HashMap<(ScopeId, Namespace), bool> {
        let modules = self
            .syntax_map
            .items()
            .filter_map(|item| {
                let SyntaxItemKind::SymbolReference(symbol) = item.kind else {
                    return None;
                };
                let Symbol::Module(module) = self.ctx.symbol(symbol) else {
                    return None;
                };
                Some((
                    (&item.source_kind, Range::<usize>::from(item.span)),
                    module.scope,
                ))
            })
            .collect::<HashMap<_, _>>();

        let mut globs = HashMap::<_, Vec<_>>::new();
        let mut pending = Vec::new();
        for &id in scopes {
            let scope = self.ctx.scope(id);
            for &ns in namespaces {
                if let Some(binding) = scope.item_with_import(ns, &plan.name)
                    && self.could_refer_to(binding, plan.target)
                {
                    pending.push((id, ns, scope.is_item_exported(binding.0)));
                }
            }

            for import in scope.imports() {
                let import = self.ctx.import(import);
                if !matches!(import.items, Items::All(_)) {
                    continue;
                }
                let source = if let Some(last) = import.path.last() {
                    let Some(loc) = last.srcloc() else { continue };
                    let Some(&source) = modules.get(&(&import.source.kind, loc.span.clone()))
                    else {
                        continue;
                    };
                    source
                } else {
                    // A parent glob also imports the file's siblings unless a local
                    // module would take precedence over the new sibling name.
                    if let Some(parent) = plan.module.as_ref().and_then(|module| module.parent)
                        && self.ctx.scope(import.base_scope).module(new_name).is_none()
                        && self
                            .ctx
                            .sibling_item(import.base_scope, Namespace::Module, &plan.name)
                            .is_some_and(|binding| self.could_refer_to(binding, plan.target))
                    {
                        globs
                            .entry(self.ctx.module(parent).scope)
                            .or_default()
                            .push((id, import));
                    }
                    import.base_scope
                };
                globs.entry(source).or_default().push((id, import));
            }
        }

        let mut imported = HashMap::new();
        let mut visited = HashSet::new();
        while let Some((source, ns, public)) = pending.pop() {
            if !visited.insert((source, ns, public)) {
                continue;
            }
            for &(id, import) in globs.get(&source).into_iter().flatten() {
                // A direct parent glob also brings in private items, but can't export them.
                if !public && !import.path.is_empty() {
                    continue;
                }
                // A local declaration or named import still wins over a glob.
                if let Some((_, via)) = self.ctx.scope(id).item_with_import(ns, new_name)
                    && via.is_none_or(|via| !matches!(self.ctx.import(via).items, Items::All(_)))
                {
                    continue;
                }
                let exported = public && import.exported;
                *imported.entry((id, ns)).or_default() |= exported;
                pending.push((id, ns, exported));
            }
        }
        imported
    }

    /// The namespaces that a name for the target is looked up in. An enum is also the namespace of
    /// its variants, and a variant without fields is also a constant.
    fn namespaces(&self, target: Target<'_>) -> Vec<Namespace> {
        match target {
            Target::Symbol(symbol) => match self.ctx.symbol(symbol) {
                Symbol::Module(_) => vec![Namespace::Module],
                _ => vec![Namespace::Value],
            },
            Target::Type(ty) => {
                let mut namespaces = vec![Namespace::Type];

                if self.ctx.enum_variants(ty).is_some() {
                    namespaces.push(Namespace::Module);
                }

                if self.ctx.is_unit_variant(ty) {
                    namespaces.push(Namespace::Value);
                }

                namespaces
            }
            Target::Field(..) => Vec::new(),
        }
    }

    /// Whether a name in a scope is about the target.
    fn has_target(
        &self,
        scope: &Scope,
        namespaces: &[Namespace],
        name: &str,
        target: Target<'_>,
    ) -> bool {
        namespaces.iter().any(|&namespace| {
            scope
                .item_with_import(namespace, name)
                .is_some_and(|binding| self.could_refer_to(binding, target))
        })
    }

    /// A glob import can bind one declaration while another is just as likely.
    fn could_refer_to(&self, (item, import): (Item, Option<ImportId>), target: Target<'_>) -> bool {
        let declaration = Declaration::from(item);
        std::iter::once(declaration)
            .chain(self.ctx.ambiguous_alternatives(import, declaration))
            .any(|decl| self.declaration_target(decl) == target)
    }

    /// What a reference to an item in a scope is about.
    fn declaration_target(&self, declaration: Declaration) -> Target<'static> {
        match self.ctx.reference_target(declaration) {
            Declaration::Symbol(symbol) => Target::Symbol(symbol),
            Declaration::Type(ty) => Target::Type(ty),
        }
    }
}

/// The token of a file that's the name at a span. The text is compared first, since it rules out
/// nearly every span without looking for its token.
fn name_token(file: &File, span: TextRange, name: &str) -> Option<SyntaxToken> {
    if file.source.text.get(Range::<usize>::from(span)) != Some(name) {
        return None;
    }

    file.document
        .syntax()
        .token_at_offset(span.start())
        .right_biased()
        .filter(|token| token.text_range() == span)
}

/// Whether a scope has the name in one of the namespaces.
fn has_name(scope: &Scope, namespaces: &[Namespace], name: &str) -> bool {
    namespaces
        .iter()
        .any(|&namespace| scope.item(namespace, name).is_some())
}

/// What a name could be about, going by where it's written.
struct PossibleUse {
    /// How it's looked up, if it could be the name of a declaration.
    name: Option<Lookup>,
    /// Whether it could be the name of a field.
    field: bool,
}

/// Where a name is looked up.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Lookup {
    /// The scopes around it.
    Scopes,
    /// What the path before it leads to.
    Path,
    /// Any scope in the file, since the parser skipped it. It might be meant to be in another place
    /// than it seems, such as in a function that an extra `}` ended early.
    Unknown,
}

/// Index resolved spans once per rename, so checking each file or import doesn't require a
/// separate pass over the whole project. A shorthand can be both a field and a name.
#[derive(Default)]
struct Resolved<'a> {
    names: HashSet<(&'a SourceKind, TextRange)>,
    fields: HashSet<(&'a SourceKind, TextRange)>,
    scopes: HashMap<&'a SourceKind, Vec<(TextRange, ScopeId)>>,
}

impl<'a> Resolved<'a> {
    fn new(cache: &'a Cache) -> Self {
        let mut resolved = Self::default();
        for item in cache.syntax_map.items() {
            let key = (&item.source_kind, item.span);
            if let SyntaxItemKind::Scope(scope) = item.kind {
                resolved
                    .scopes
                    .entry(&item.source_kind)
                    .or_default()
                    .push((item.span, scope));
            }
            match cache.classify(&item.kind) {
                Some((_, Role::FileModule)) => {}
                Some((Target::Field(owner, name), _)) => {
                    if cache.has_field(owner, name, &item.kind) {
                        resolved.fields.insert(key);
                    }
                }
                Some(_) => {
                    resolved.names.insert(key);
                }
                None => {}
            }
        }
        resolved
    }

    fn file_scopes(&self, file: &File) -> impl Iterator<Item = (TextRange, ScopeId)> + '_ {
        self.scopes
            .get(&file.source.kind)
            .into_iter()
            .flatten()
            .copied()
    }

    fn innermost(&self, file: &File, span: TextRange) -> Option<ScopeId> {
        super::innermost_scope(self.file_scopes(file), span.start().into())
    }

    fn scopes(&self, cache: &Cache, file: &File, span: TextRange) -> Vec<ScopeId> {
        cache.scope_chain(self.innermost(file, span)).0
    }

    fn unresolved_uses(
        &self,
        file: &File,
        name: &str,
    ) -> impl Iterator<Item = (SyntaxToken, PossibleUse)> {
        file.source
            .text
            .contains(name)
            .then(|| file.document.syntax().descendants_with_tokens())
            .into_iter()
            .flatten()
            .filter_map(NodeOrToken::into_token)
            .filter(move |token| token.text() == name)
            .filter_map(move |token| {
                let mut possible = possible_use(&token)?;
                let key = (&file.source.kind, token.text_range());
                if self.names.contains(&key) {
                    possible.name = None;
                }
                possible.field &= !self.fields.contains(&key);
                (possible.name.is_some() || possible.field).then_some((token, possible))
            })
    }

    /// Whether a file imports everything from a module that the compiler didn't resolve.
    fn has_unresolved_glob(&self, file: &File) -> bool {
        file.document
            .syntax()
            .descendants()
            .filter_map(AstImportPath::cast)
            .filter(|path| path.segments().any(|segment| segment.star().is_some()))
            .filter_map(|path| {
                // The path of `a::{*}` is in the braces, and only has the `*`
                path.syntax()
                    .ancestors()
                    .filter_map(AstImportPath::cast)
                    .find_map(|path| path.segments().filter_map(|segment| segment.name()).last())
            })
            .any(|module| {
                !self
                    .names
                    .contains(&(&file.source.kind, module.text_range()))
            })
    }
}

/// Whether the leading `super` segments walk out of exactly the inline modules in the file.
fn through_file_scope(token: &SyntaxToken) -> bool {
    let mut depth = 0;
    // A group like super::{utils} has a separate path inside the braces.
    for segment in token
        .parent_ancestors()
        .take_while(|node| {
            matches!(
                node.kind(),
                SyntaxKind::PathSegment | SyntaxKind::ImportPathSegment | SyntaxKind::ImportPath
            )
        })
        .filter(|node| node.kind() != SyntaxKind::ImportPath)
    {
        let mut previous = segment.prev_sibling();
        while let Some(prefix) = previous {
            let name = AstPathSegment::cast(prefix.clone())
                .and_then(|segment| segment.name())
                .or_else(|| {
                    AstImportPathSegment::cast(prefix.clone()).and_then(|segment| segment.name())
                });
            if name.is_none_or(|name| name.text() != "super") {
                return false;
            }
            depth += 1;
            previous = prefix.prev_sibling();
        }
    }
    depth > 0
        && depth
            == token
                .parent_ancestors()
                .filter(|node| node.kind() == SyntaxKind::ModuleItem)
                .count()
}

/// The namespace a path looks in first, before falling back to other kinds of declarations.
fn preferred_namespace(token: &SyntaxToken) -> Option<Namespace> {
    let segment = token.parent()?;
    if segment.kind() == SyntaxKind::StructInitializerField && shorthand_field(token) {
        return Some(Namespace::Value);
    }
    if segment.kind() != SyntaxKind::PathSegment {
        return None;
    }
    if segment
        .next_sibling()
        .is_some_and(|next| next.kind() == SyntaxKind::PathSegment)
    {
        return Some(Namespace::Module);
    }
    let path = segment.parent()?;
    match path.kind() {
        SyntaxKind::PathType => Some(Namespace::Type),
        SyntaxKind::PathExpr if path.parent()?.kind() == SyntaxKind::StructInitializerExpr => {
            Some(Namespace::Type)
        }
        SyntaxKind::PathExpr => Some(Namespace::Value),
        _ => None,
    }
}

/// A bare underscore matches any type in a match arm and leaves a function argument to be
/// inferred. Elsewhere, including the arguments of a type, it can name a declaration.
fn is_placeholder(token: &SyntaxToken) -> bool {
    let Some(ty) = token.parent_ancestors().nth(1).and_then(AstType::cast) else {
        return false;
    };
    if !ty.is_placeholder() {
        return false;
    }
    let Some(parent) = ty.syntax().parent() else {
        return false;
    };
    match parent.kind() {
        SyntaxKind::MatchArm => true,
        SyntaxKind::GenericArguments => parent
            .parent()
            .and_then(|segment| segment.first_token())
            .is_some_and(|name| preferred_namespace(&name) == Some(Namespace::Value)),
        _ => false,
    }
}

fn possible_use(token: &SyntaxToken) -> Option<PossibleUse> {
    if token.text() == "_" && is_placeholder(token) {
        return None;
    }

    // The parser skipped it, so there's no telling what it's meant to be
    if token.kind() == SyntaxKind::Error {
        return Some(PossibleUse {
            name: Some(Lookup::Unknown),
            field: true,
        });
    }

    let lookup = if is_unqualified(token) {
        Lookup::Scopes
    } else {
        Lookup::Path
    };

    let parent = token.parent()?;

    match parent.kind() {
        SyntaxKind::PathSegment | SyntaxKind::ImportPathSegment => Some(PossibleUse {
            name: Some(lookup),
            field: false,
        }),
        SyntaxKind::StructInitializerField => Some(PossibleUse {
            name: shorthand_field(token).then_some(lookup),
            field: true,
        }),
        // The name after `...` is a binding
        SyntaxKind::StructFieldBinding
            if AstStructFieldBinding::cast(parent)?.spread().is_some() =>
        {
            None
        }
        SyntaxKind::StructFieldBinding | SyntaxKind::FieldAccessExpr => Some(PossibleUse {
            name: None,
            field: true,
        }),
        _ => None,
    }
}

/// Checks that a name can be given to a declaration.
fn check_name(name: &str) -> Result<(), String> {
    if name == "_" || !is_identifier(name) {
        return Err(format!("`{name}` isn't a valid name"));
    }

    Ok(())
}

/// Whether the text is one identifier, rather than a keyword or anything else.
pub(super) fn is_identifier(text: &str) -> bool {
    let mut tokens = Lexer::new(text);

    matches!(tokens.next(), Some(token) if token.kind == TokenKind::Ident && token.span.len() == text.len())
}

/// Whether the name is a field in a struct initializer or a struct binding that's written without
/// a value or a binding of its own, such as `x` in `Point { x }` or `let { x } = point;`. It's
/// then both the field and the binding with the same name.
fn shorthand_field(token: &SyntaxToken) -> bool {
    let Some(parent) = token.parent() else {
        return false;
    };

    if let Some(field) = AstStructInitializerField::cast(parent.clone()) {
        return field.expr().is_none();
    }

    AstStructFieldBinding::cast(parent)
        .is_some_and(|field| field.binding().is_none() && field.spread().is_none())
}

/// Whether the name is looked up in the scopes around it, rather than in the module that the path
/// before it names.
fn is_unqualified(token: &SyntaxToken) -> bool {
    let Some(parent) = token.parent() else {
        return false;
    };

    let first = parent
        .prev_sibling()
        .is_none_or(|sibling| sibling.kind() != parent.kind());

    match parent.kind() {
        SyntaxKind::PathSegment => first,
        // The paths in the braces of an import continue the path before them
        SyntaxKind::ImportPathSegment => {
            first
                && parent
                    .parent()
                    .and_then(|path| path.parent())
                    .is_some_and(|item| item.kind() == SyntaxKind::ImportItem)
        }
        SyntaxKind::StructInitializerField => true,
        _ => false,
    }
}

/// A module that's a file or a directory of the project, given the directory that the tree is in
/// and the entries that lead to that directory.
fn module_path(
    tree: &FileTree,
    module: SymbolId,
    parent: Option<&FileTree>,
    entries: &mut Vec<String>,
) -> Option<ModulePath> {
    if tree.module() == module {
        return Some(ModulePath {
            entries: entries.clone(),
            file: match tree {
                FileTree::File(file) => match &file.source.kind {
                    SourceKind::File(path) => Some(PathBuf::from(path)),
                    SourceKind::Std(_) => return None,
                },
                FileTree::Directory(_) => None,
            },
            parent: parent.map(FileTree::module),
        });
    }

    let FileTree::Directory(directory) = tree else {
        return None;
    };

    directory.children.iter().find_map(|child| {
        entries.push(match child {
            FileTree::File(file) => format!("{}.rue", file.name),
            FileTree::Directory(directory) => directory.name.clone(),
        });

        let found = module_path(child, module, Some(tree), entries);
        entries.pop();
        found
    })
}

/// Adds each file of the tree, with the entries that lead to it from the directory that the
/// tree is in.
fn file_entries<'a>(
    tree: &'a FileTree,
    entries: &mut PathBuf,
    files: &mut Vec<(PathBuf, &'a File)>,
) {
    match tree {
        FileTree::File(file) => files.push((entries.clone(), file)),
        FileTree::Directory(directory) => {
            for child in &directory.children {
                entries.push(match child {
                    FileTree::File(file) => format!("{}.rue", file.name),
                    FileTree::Directory(directory) => directory.name.clone(),
                });

                file_entries(child, entries, files);
                entries.pop();
            }
        }
    }
}
