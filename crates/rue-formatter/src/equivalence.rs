use std::collections::{HashMap, HashSet};

use rue_ast::{AstDocument, AstMatchArm, AstNode};

use crate::{
    FormatError,
    ordering::{plan_document, plan_import_groups},
    token_stream::{Gap, TokenSpan, TokenStream},
};

/// Produces a canonical, ownership-sensitive comment signature. Reorderable
/// imports and paths are keyed by their significant-token content, while the
/// role and order of each comment within that unit remain significant.
pub fn comment_signature(
    document: &AstDocument,
    stream: &TokenStream,
) -> Result<Vec<String>, FormatError> {
    let document_plan = plan_document(document, stream)?;
    let import_groups = plan_import_groups(document.syntax(), stream)?;
    let mut signature = Vec::new();
    let mut covered_gaps = HashSet::new();

    // The commas after match arms that end with a brace are left out, so they aren't counted
    let mut omitted_commas = HashSet::new();
    for arm in document
        .syntax()
        .descendants()
        .filter_map(AstMatchArm::cast)
    {
        if let Some(comma) = arm.removable_comma() {
            let id = stream.token_id_at_offset(usize::from(comma.text_range().start()))?;
            omitted_commas.insert(id.index());
        }
    }

    append_trivia(&mut signature, "file", "header", &document_plan.header);
    append_trivia(&mut signature, "file", "footer", &document_plan.footer);
    covered_gaps.insert(stream.end_boundary().index());

    let document_units: Vec<_> = document_plan
        .items
        .iter()
        .map(|item| {
            covered_gaps.insert(item.span.start().index());
            let anchor = item.identity_key.clone();
            append_trivia(&mut signature, &anchor, "leading", &item.leading);
            append_trivia(&mut signature, &anchor, "trailing", &item.trailing);
            (item.span, anchor)
        })
        .collect();

    let mut path_units = Vec::new();
    for (open, group) in &import_groups {
        let group_key = group
            .items
            .iter()
            .map(|item| item.identity_key.clone())
            .collect::<Vec<_>>()
            .join("|");
        let anchor = format!("group:{group_key}");
        append_trivia(&mut signature, &anchor, "dangling-open", &group.opening);
        append_trivia(&mut signature, &anchor, "dangling-close", &group.closing);
        covered_gaps.insert(open.index() + 1);
        let close = stream.matching_brace(*open)?;
        covered_gaps.insert(close.index());

        for item in &group.items {
            let anchor = format!("path:{}", item.identity_key);
            covered_gaps.insert(item.span.start().index());
            if let Some(comma) = item.comma {
                covered_gaps.insert(comma.index());
            }
            append_trivia(&mut signature, &anchor, "leading", &item.leading);
            append_trivia(&mut signature, &anchor, "before-comma", &item.before_comma);
            append_trivia(&mut signature, &anchor, "trailing", &item.trailing);
            path_units.push((item.span, anchor));
        }
    }

    // The comments on either side of a comma that's left out end up next to each other, so they're
    // counted together
    let mut orders = HashMap::<(Option<usize>, usize), usize>::new();

    for (boundary, gap) in stream.gaps() {
        let gap_index = boundary.index();
        if gap.comments.is_empty() || covered_gaps.contains(&gap_index) {
            continue;
        }
        // Paths can be nested in other paths through import groups, so the gap belongs to the
        // innermost path that contains it. Taking the first one instead would depend on the
        // iteration order of the import groups.
        let unit = path_units
            .iter()
            .filter(|(span, _)| contains_gap(*span, gap_index))
            .min_by_key(|(span, _)| span.end().index() - span.start().index())
            .or_else(|| {
                document_units
                    .iter()
                    .find(|(span, _)| contains_gap(*span, gap_index))
            });
        let (anchor, relative_gap) = unit.map_or(("file", gap_index), |(span, anchor)| {
            (
                anchor.as_str(),
                normalized_relative_gap(stream, *span, gap_index, &omitted_commas),
            )
        });
        for comment in &gap.comments {
            let order = orders
                .entry((unit.map(|(span, _)| span.start().index()), relative_gap))
                .or_default();
            signature.push(format!(
                "{anchor}\0inner:{relative_gap}:{order}\0{:?}\0{}",
                comment.kind, comment.text
            ));
            *order += 1;
        }
    }

    signature.sort();
    Ok(signature)
}

fn append_trivia(signature: &mut Vec<String>, anchor: &str, role: &str, gap: &Gap) {
    for (order, comment) in gap.comments.iter().enumerate() {
        signature.push(format!(
            "{anchor}\0{role}:{order}\0{:?}\0{}",
            comment.kind, comment.text
        ));
    }
}

fn normalized_relative_gap(
    stream: &TokenStream,
    span: TokenSpan,
    gap: usize,
    omitted_commas: &HashSet<usize>,
) -> usize {
    (span.start().index()..gap)
        .filter(|index| {
            !is_optional_trailing_comma(stream, *index) && !omitted_commas.contains(index)
        })
        .count()
}

fn is_optional_trailing_comma(stream: &TokenStream, index: usize) -> bool {
    stream.token_id(index).is_ok_and(|id| {
        stream.token(id).kind == rue_parser::T![,]
            && stream.next_token(id).is_some_and(|next| {
                matches!(
                    stream.token(next).kind,
                    rue_parser::T![')']
                        | rue_parser::T![']']
                        | rue_parser::T!['}']
                        | rue_parser::T![>]
                )
            })
    })
}

fn contains_gap(span: TokenSpan, gap: usize) -> bool {
    span.start().index() < gap && gap < span.end().index()
}
