use std::collections::{HashSet, VecDeque};

use indexmap::IndexMap;
use rowan::TextSize;
use rue_ast::{AstImportItem, AstItem, AstModuleItem, AstNode, AstPathSegment};
use rue_compiler::CompletionContext;
use rue_hir::{Item, Namespace, ScopeId, Symbol, SymbolId};
use rue_parser::SyntaxKind;
use tower_lsp_server::ls_types::{CompletionItem, TextEdit};

use super::auto_import_groups::Groups;
use super::rename::is_identifier;
use super::{Cache, Scopes, fuzzy_match};
use crate::position::source_range;

struct ImportSite {
    module: SymbolId,
    groups: Groups,
    offset: usize,
    suffix: String,
    qualifier: bool,
}

impl Cache {
    /// Find the enclosing module and insert before its first item, leaving inner attributes
    /// above the imports and documentation attached to the item it describes.
    fn import_site(&self, index: usize, context: &CompletionContext) -> Option<ImportSite> {
        let token = self.tokens_at(TextSize::from(index as u32)).left_biased()?;
        let segment = AstPathSegment::cast(token.parent()?)?;
        if token.kind() != SyntaxKind::Ident || segment.separator().is_some() {
            return None;
        }

        // StructFields covers the whole initializer, including its leading type path.
        if matches!(context, CompletionContext::StructFields { .. })
            && segment.syntax().parent()?.parent()?.kind() != SyntaxKind::StructInitializerExpr
        {
            return None;
        }

        let file = self.tree.find(&self.source.kind)?;
        let mut module = file.module;
        let mut first = file.document.items().next()?;
        let modules = token
            .parent_ancestors()
            .filter_map(AstModuleItem::cast)
            .collect::<Vec<_>>();
        for node in modules.iter().rev() {
            module = self
                .ctx
                .scope(self.ctx.module(module).scope)
                .module(node.name()?.text())?;
            first = node.items().next()?;
        }

        let imports = first
            .syntax()
            .parent()?
            .children()
            .filter_map(AstImportItem::cast);
        let groups = Groups::collect(&self.source, imports);
        let text = &self.source.text;
        let mut offset = usize::from(first.syntax().text_range().start());
        let mut prev = first.syntax().first_token()?.prev_token();
        while let Some(t) = prev {
            if t.kind() == SyntaxKind::LineComment && t.text().starts_with("///") {
                offset = usize::from(t.text_range().start());
            } else if t.kind() != SyntaxKind::Whitespace {
                break;
            }
            prev = t.prev_token();
        }
        let line = text[..offset].rsplit(['\r', '\n']).next()?;
        let newline = if text.contains("\r\n") {
            "\r\n"
        } else if text.contains('\r') {
            "\r"
        } else {
            "\n"
        };
        // Keep adjacent imports together and separate the group from the first declaration.
        let suffix = if matches!(first, AstItem::ImportItem(_)) {
            if line.trim().is_empty() {
                format!("{newline}{line}")
            } else {
                " ".to_string()
            }
        } else {
            let indent = &line[..line.len() - line.trim_start().len()];
            let extra = if !modules.is_empty() && !line.trim().is_empty() {
                "    "
            } else {
                ""
            };
            format!("{newline}{newline}{indent}{extra}")
        };
        Some(ImportSite {
            module,
            groups,
            offset,
            suffix,
            qualifier: segment
                .syntax()
                .next_sibling()
                .is_some_and(|node| node.kind() == SyntaxKind::PathSegment),
        })
    }

    pub(super) fn auto_imports(
        &mut self,
        scopes: &Scopes,
        index: usize,
        partial: &str,
        context: &CompletionContext,
    ) -> Vec<CompletionItem> {
        let Some(site) = self.import_site(index, context) else {
            return vec![];
        };
        let Some(&cursor) = scopes.0.first() else {
            return vec![];
        };
        let range = source_range(&self.source, site.offset, site.offset);
        let mut queue = VecDeque::new();
        let mut roots = HashSet::new();
        for &scope in &scopes.0 {
            for (name, item) in self.ctx.scope(scope).items(Namespace::Module) {
                if roots.insert(name.clone())
                    && self.importable(scope, item)
                    && is_identifier(&name)
                {
                    queue.push_back((item.symbol().unwrap(), name, false));
                }
            }
        }
        queue.push_back((self.tree.module(), "project".to_string(), true));
        let mut parent = self.ctx.module(site.module).parent;
        let mut path = "super".to_string();
        while let Some(module) = parent {
            queue.push_back((module, path.clone(), true));
            path.push_str("::super");
            parent = self.ctx.module(module).parent;
        }

        // Start with paths already used here, even if a shorter spelling also
        // reaches the module (e.g. project::math and math).
        let preferred = site
            .groups
            .parents()
            .filter_map(|path| {
                let (module, members) = self.group_parent(&queue, path)?;
                Some((module, path.to_string(), members))
            })
            .collect::<Vec<_>>();
        for entry in preferred.into_iter().rev() {
            queue.push_front(entry);
        }

        // Breadth first so a direct re-export wins over a longer path. Module re-exports
        // can form cycles. Members through super/project can also include private names.
        let mut visited = HashSet::new();
        let mut offered = HashSet::new();
        let mut results = Vec::new();
        while let Some((module, path, members)) = queue.pop_front() {
            if module == site.module || !visited.insert((module, members)) {
                continue;
            }
            let Symbol::Module(module) = self.ctx.symbol(module) else {
                continue;
            };
            let scope = module.scope;
            // A named import brings in every exported namespace with this spelling.
            let mut names = IndexMap::<String, (u32, Vec<Item>)>::new();
            for ns in Namespace::ALL {
                let items = if members {
                    self.ctx.module_members(scope, ns)
                } else {
                    self.ctx.scope(scope).exported_items(ns)
                };
                for (name, item) in items {
                    if let Item::Module(child) = item
                        && self.importable(scope, item)
                        && is_identifier(&name)
                    {
                        queue.push_back((child, format!("{path}::{name}"), false));
                    }
                    if let Some(score) = fuzzy_match(partial, &name) {
                        let (_, items) = names.entry(name).or_insert_with(|| (score, Vec::new()));
                        items.push(item);
                    }
                }
            }
            for (name, (score, items)) in names {
                if !is_identifier(&name)
                    || items.iter().any(|&item| {
                        !self.importable(scope, item)
                            || item == Item::Module(site.module)
                            || self
                                .ctx
                                .resolve_item_in(cursor, item.namespace(), &name)
                                .is_some()
                    })
                {
                    continue;
                }
                let Some(item) = items.into_iter().find(|&item| match item {
                    _ if site.qualifier => matches!(item, Item::Module(_)),
                    Item::Value(symbol) => self.completes_symbol(context, symbol, false),
                    Item::Module(symbol) => self.completes_symbol(context, symbol, true),
                    Item::Type(ty) => {
                        let context = if matches!(context, CompletionContext::StructFields { .. }) {
                            &CompletionContext::Expression
                        } else {
                            context
                        };
                        self.completes_type(context, ty, &name, &HashSet::new())
                    }
                }) else {
                    continue;
                };
                if !offered.insert((name.clone(), item)) {
                    continue;
                }
                let mut completion = self.module_completion(scopes, scope, name.clone(), item);
                let import = format!("{path}::{name}");
                completion.label_details.as_mut().unwrap().description = Some(import.clone());
                completion.detail = Some(format!("import {import}"));
                let edit = site.groups.edit(&path, &name).unwrap_or_else(|| {
                    TextEdit::new(range, format!("import {import};{}", site.suffix))
                });
                completion.additional_text_edits = Some(vec![edit]);
                results.push((score, completion));
            }
        }
        results.sort_by_key(|(score, _)| std::cmp::Reverse(*score));
        results.into_iter().map(|(_, item)| item).collect()
    }

    fn group_parent(
        &self,
        roots: &VecDeque<(SymbolId, String, bool)>,
        path: &str,
    ) -> Option<(SymbolId, bool)> {
        // The longest matching root accounts for repeated super segments.
        let &(mut module, ref root, mut members) = roots.iter().rev().find(|(_, root, _)| {
            path == root
                || path
                    .strip_prefix(root)
                    .is_some_and(|rest| rest.starts_with("::"))
        })?;
        let Some(rest) = path.strip_prefix(root)?.strip_prefix("::") else {
            return Some((module, members));
        };
        for name in rest.split("::") {
            let Symbol::Module(parent) = self.ctx.symbol(module) else {
                return None;
            };
            let scope = parent.scope;
            let (item, _) = self.ctx.module_member(scope, Namespace::Module, name)?;
            if !self.importable(scope, item)
                || (!members && !self.ctx.scope(scope).is_item_exported(item))
            {
                return None;
            }
            module = item.symbol()?;
            members = false;
        }
        Some((module, members))
    }

    fn importable(&self, scope: ScopeId, item: Item) -> bool {
        let via = self.ctx.scope(scope).item_import(item);
        !self.ctx.is_error_item(item) && !self.ctx.is_ambiguous_import(via, item.into())
    }
}
