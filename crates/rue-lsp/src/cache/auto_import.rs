use std::collections::{HashSet, VecDeque};

use indexmap::IndexMap;
use rowan::TextSize;
use rue_ast::{AstModuleItem, AstNode, AstPathSegment};
use rue_compiler::CompletionContext;
use rue_hir::{Declaration, Item, Namespace, ScopeId, Symbol, SymbolId};
use rue_parser::SyntaxKind;
use tower_lsp_server::ls_types::{CompletionItem, TextEdit};

use super::rename::is_identifier;
use super::{Cache, Scopes, create_completion_item, documented, fuzzy_match};
use crate::position::source_range;

struct ImportSite {
    module: SymbolId,
    offset: usize,
    suffix: String,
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
        let indent = text[..offset].rsplit(['\r', '\n']).next()?;
        let suffix = if indent.trim().is_empty() {
            let newline = if text.contains("\r\n") {
                "\r\n"
            } else if text.contains('\r') {
                "\r"
            } else {
                "\n"
            };
            format!("{newline}{indent}")
        } else {
            " ".to_string()
        };
        Some(ImportSite {
            module,
            offset,
            suffix,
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
                    && !self.ctx.is_error_item(item)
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
            let mut names = IndexMap::<String, Vec<Item>>::new();
            for ns in Namespace::ALL {
                let items = if members {
                    self.ctx.module_members(scope, ns)
                } else {
                    self.ctx.scope(scope).exported_items(ns)
                };
                for (name, item) in items {
                    if let Item::Module(child) = item
                        && !self.ctx.is_error_item(item)
                        && is_identifier(&name)
                    {
                        queue.push_back((child, format!("{path}::{name}"), false));
                    }
                    names.entry(name).or_default().push(item);
                }
            }
            for (name, items) in names {
                let Some(score) = fuzzy_match(partial, &name) else {
                    continue;
                };
                if !is_identifier(&name)
                    || items.iter().any(|&item| {
                        self.ctx.is_error_item(item)
                            || item == Item::Module(site.module)
                            || self
                                .ctx
                                .resolve_item_in(cursor, item.namespace(), &name)
                                .is_some()
                    })
                {
                    continue;
                }
                let Some((item, mut completion)) = items.into_iter().find_map(|item| {
                    self.import_completion(scopes, context, scope, &name, item)
                        .map(|c| (item, c))
                }) else {
                    continue;
                };
                if !offered.insert((name.clone(), item)) {
                    continue;
                }
                let import = format!("{path}::{name}");
                completion.label_details.as_mut().unwrap().description = Some(import.clone());
                completion.detail = Some(format!("import {import}"));
                completion.additional_text_edits = Some(vec![TextEdit::new(
                    range,
                    format!("import {import};{}", site.suffix),
                )]);
                results.push((score, completion));
            }
        }
        results.sort_by_key(|(score, _)| std::cmp::Reverse(*score));
        results.into_iter().map(|(_, item)| item).collect()
    }

    fn import_completion(
        &mut self,
        scopes: &Scopes,
        context: &CompletionContext,
        scope: ScopeId,
        name: &str,
        item: Item,
    ) -> Option<CompletionItem> {
        let (kind, detail) = match item {
            Item::Type(ty)
                if self.completes_type(
                    if matches!(context, CompletionContext::StructFields { .. }) {
                        &CompletionContext::Expression
                    } else {
                        context
                    },
                    ty,
                    name,
                    &HashSet::new(),
                ) =>
            {
                (
                    Some(self.type_kind(ty)),
                    self.inner_type(ty).map(|ty| self.type_name(scopes, ty)),
                )
            }
            Item::Module(symbol) | Item::Value(symbol)
                if self.completes_symbol(context, symbol, matches!(item, Item::Module(_))) =>
            {
                let detail = matches!(item, Item::Value(_)).then(|| {
                    let ty = self.ctx.symbol_type_in(scope, symbol);
                    self.symbol_detail(scopes, symbol, ty)
                });
                (self.symbol_kind(symbol), detail)
            }
            _ => return None,
        };
        Some(documented(
            create_completion_item(name.to_string(), kind, detail),
            self.documentation(Declaration::from(item)),
        ))
    }
}
