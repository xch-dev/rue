use std::path::Path;
use std::sync::Arc;

use rue_compiler::{Compiler, Error, FileTree, SyntaxItemKind};
use rue_diagnostic::{Source, SourceKind};
use rue_hir::{Item, Namespace, ScopeId, SymbolId};
use rue_options::CompilerOptions;

use super::{Cache, hover_declaration};

/// The documentation of an item in the standard library, as it's shown on hover.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct StdDoc {
    /// The file that declares the item, such as `std/list.rue`, unless it's built in or a module
    /// that's a directory.
    pub file: Option<String>,
    /// The item's declaration, without its body.
    pub declaration: String,
    /// The item's doc comment, which is Markdown, or what a module exports.
    pub documentation: Option<String>,
}

/// Looks up what the standard library exports with a name, along with its modules and what's built
/// into the compiler. More than one item can have the same name, such as a type and a function.
pub fn std_docs(name: &str) -> Result<Vec<StdDoc>, Error> {
    Ok(std_cache()?.std_docs(name))
}

/// The standard library, without a project.
fn std_cache() -> Result<Cache, Error> {
    let mut ctx = Compiler::new(CompilerOptions::default());
    let tree = FileTree::empty(&mut ctx)?;
    let source = Source::new(Arc::from(""), SourceKind::Std(String::new()));
    Ok(Cache::new(ctx, tree, source, Path::new(".")))
}

/// A module of the standard library, with the file that it's in, unless it's a directory.
type StdModule = (SymbolId, Option<String>);

impl Cache {
    fn std_docs(&mut self, name: &str) -> Vec<StdDoc> {
        let modules = self.std_modules();

        // The prelude exports most items again, so each is only kept once
        let mut items: Vec<Item> = Vec::new();

        let mut named = self.scope_items(self.ctx.builtins().scope);
        for (module, _) in &modules {
            named.extend(self.exports(self.ctx.module(*module).scope));
        }

        for (exported, item) in named {
            if exported == name && !matches!(item, Item::Module(_)) && !items.contains(&item) {
                items.push(item);
            }
        }

        // A function can have the same name as the module that it's in, such as `tree_hash`, and is
        // what's more likely to be looked up
        if items.is_empty() {
            return self.module_docs(&modules, name).into_iter().collect();
        }

        items
            .into_iter()
            .filter_map(|item| self.item_docs(item))
            .collect()
    }

    /// Every module of the standard library.
    fn std_modules(&self) -> Vec<StdModule> {
        let mut modules: Vec<StdModule> = self
            .syntax_map
            .items()
            .filter_map(|item| match (&item.kind, &item.source_kind) {
                (SyntaxItemKind::FileModule(module), SourceKind::Std(_)) => {
                    Some((*module, Some(item.source_kind.display(Path::new(".")))))
                }
                _ => None,
            })
            .collect();

        // A directory isn't declared in a file, but it's exported by the module that it's in
        let mut index = 0;

        while let Some(&(module, _)) = modules.get(index) {
            for (_, item) in self.exports(self.ctx.module(module).scope) {
                if let Item::Module(module) = item
                    && modules.iter().all(|(other, _)| *other != module)
                {
                    modules.push((module, None));
                }
            }

            index += 1;
        }

        modules
    }

    fn exports(&self, scope: ScopeId) -> Vec<(String, Item)> {
        Namespace::ALL
            .into_iter()
            .flat_map(|namespace| self.ctx.scope(scope).exported_items(namespace))
            .collect()
    }

    fn scope_items(&self, scope: ScopeId) -> Vec<(String, Item)> {
        Namespace::ALL
            .into_iter()
            .flat_map(|namespace| self.ctx.scope(scope).items(namespace))
            .collect()
    }

    /// What's shown when hovering over where an item is declared, or used if it's built in.
    fn item_docs(&mut self, item: Item) -> Option<StdDoc> {
        let declared = self
            .syntax_map
            .items()
            .find(|other| match (&other.kind, item) {
                (SyntaxItemKind::SymbolDeclaration(other), Item::Value(symbol)) => *other == symbol,
                (SyntaxItemKind::TypeDeclaration(other), Item::Type(ty)) => *other == ty,
                _ => false,
            })
            .map(|item| (item.source_kind.clone(), item.span.start().into()));

        let scopes = match &declared {
            Some((kind, index)) => self.scopes_in(kind, *index),
            None => self.scope_chain(Some(self.ctx.builtins().scope)),
        };

        let hovered = match item {
            Item::Value(symbol) | Item::Module(symbol) => self.hover_symbol(&scopes, symbol)?,
            Item::Type(ty) => self.hover_type(&scopes, ty),
        };

        Some(StdDoc {
            file: declared.map(|(kind, _)| kind.display(Path::new("."))),
            declaration: hover_declaration(&hovered.info),
            documentation: hovered.documentation,
        })
    }

    /// A module, documented by listing what it exports.
    fn module_docs(&self, modules: &[StdModule], name: &str) -> Option<StdDoc> {
        let (module, file) = modules.iter().find(|(module, _)| {
            self.ctx
                .symbol(*module)
                .name()
                .is_some_and(|module| module.text() == name)
        })?;

        let mut exports: Vec<String> = self
            .exports(self.ctx.module(*module).scope)
            .into_iter()
            .map(|(name, _)| name)
            .collect();
        exports.sort();
        exports.dedup();

        Some(StdDoc {
            file: file.clone(),
            declaration: format!("mod {name}"),
            documentation: Some(format!("Exports `{}`", exports.join("`, `"))),
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Every name that can be used from the standard library is found, and has documentation.
    #[test]
    fn every_item_is_documented() {
        let mut cache = std_cache().unwrap();

        let mut names: Vec<String> = cache
            .scope_items(cache.ctx.builtins().scope)
            .into_iter()
            .map(|(name, _)| name)
            .collect();

        for (module, _) in cache.std_modules() {
            let scope = cache.ctx.module(module).scope;
            names.extend(cache.exports(scope).into_iter().map(|(name, _)| name));
        }

        for name in ["INFINITY_G1", "unchecked_cast", "conditions", "List"] {
            assert!(names.iter().any(|other| other == name), "{name}");
        }

        for name in names {
            let docs = cache.std_docs(&name);
            assert!(!docs.is_empty(), "`{name}` isn't found");

            for doc in docs {
                assert!(doc.declaration.contains(&name), "{doc:?}");
                assert!(doc.documentation.is_some(), "{doc:?}");
            }
        }
    }
}
