//! Edits for plain imports with the same immediate parent. Only the final name or
//! the names inside the braces are replaced, leaving the surrounding text intact.

use indexmap::IndexMap;
use rue_ast::{AstImportItem, AstNode};
use rue_diagnostic::Source;
use rue_parser::{SyntaxKind, T};
use tower_lsp_server::ls_types::{Range, TextEdit};

use super::rename::is_identifier;
use crate::position::source_range;

#[derive(Default)]
pub(super) struct Groups(IndexMap<String, Group>);

struct Group {
    range: Range,
    names: Vec<String>,
    // A singleton needs new braces. For an existing group reuse its separator.
    separator: Option<String>,
}

impl Groups {
    pub(super) fn collect(source: &Source, imports: impl Iterator<Item = AstImportItem>) -> Self {
        let mut groups = Self::default();
        for import in imports {
            let Some((parent, group)) = parse(source, &import) else {
                continue;
            };
            if groups
                .0
                .get(&parent)
                .is_none_or(|old| old.separator.is_none() && group.separator.is_some())
            {
                groups.0.insert(parent, group);
            }
        }
        // Two spellings can resolve to the same module. Visit groups before singletons.
        groups.0.sort_by_key(|_, group| group.separator.is_none());
        groups
    }

    pub(super) fn parents(&self) -> impl Iterator<Item = &str> {
        self.0.keys().map(String::as_str)
    }

    pub(super) fn edit(&self, parent: &str, name: &str) -> Option<TextEdit> {
        let group = self.0.get(parent)?;
        let mut names = group.names.iter().map(String::as_str).collect::<Vec<_>>();
        let index = names.binary_search(&name).err()?;
        names.insert(index, name);
        let replacement = match &group.separator {
            Some(separator) => names.join(separator),
            None => format!("{{{}}}", names.join(", ")),
        };
        Some(TextEdit::new(group.range, replacement))
    }
}

fn parse(source: &Source, import: &AstImportItem) -> Option<(String, Group)> {
    let node = import.syntax();
    // Never widen the scope of a re-export or of an attribute on an import.
    if node.first_token()?.kind() != T![import] || node.last_token()?.kind() != T![;] {
        return None;
    }
    if node.descendants_with_tokens().any(|element| {
        matches!(
            element.kind(),
            SyntaxKind::LineComment | SyntaxKind::BlockComment
        )
    }) {
        return None;
    }
    let text = &source.text;
    let end = usize::from(node.text_range().end());
    let after = text[end..].trim_start_matches([' ', '\t']);
    if after.starts_with("//") || after.starts_with("/*") {
        return None;
    }

    let path = import.path()?;
    let separator = path.segments().last()?.separator()?.text_range();
    let prefix =
        &text[usize::from(path.syntax().text_range().start())..usize::from(separator.start())];
    let parent = prefix
        .split("::")
        .map(str::trim)
        .collect::<Vec<_>>()
        .join("::");
    let start = usize::from(separator.end());
    let raw = &text[start..end - 1];
    let leaf = raw.trim();
    let start = start + raw.len() - raw.trim_start().len();
    if is_identifier(leaf) {
        return Some((
            parent,
            Group {
                range: source_range(source, start, start + leaf.len()),
                names: vec![leaf.to_owned()],
                separator: None,
            },
        ));
    }

    // A flat list consists entirely of names and commas. This also rejects
    // nested paths, comments, globs and incomplete groups without editing them.
    let body = leaf.strip_prefix('{')?.strip_suffix('}')?;
    let names_text = body.trim();
    let names_text = names_text
        .strip_suffix(',')
        .unwrap_or(names_text)
        .trim_end();
    let mut names = names_text.split(',').map(str::trim).collect::<Vec<_>>();
    if !names.iter().all(|name| is_identifier(name)) {
        return None;
    }
    let leading = &body[..body.len() - body.trim_start().len()];
    let separator = if leading.contains(['\r', '\n']) {
        format!(",{leading}")
    } else {
        ", ".to_string()
    };
    if names_text.contains(['\r', '\n']) && names.join(&separator) != names_text {
        return None;
    }
    names.sort_unstable();
    let start = start + 1 + leading.len();
    Some((
        parent,
        Group {
            range: source_range(source, start, start + names_text.len()),
            names: names.into_iter().map(str::to_owned).collect(),
            separator: Some(separator),
        },
    ))
}
