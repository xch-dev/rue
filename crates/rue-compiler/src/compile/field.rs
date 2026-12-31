use std::collections::HashSet;

use rue_diagnostic::{DiagnosticKind, Note, SrcLoc};
use rue_hir::{
    BindingSymbol, FieldAccess, FieldKind, Hir, HirId, Statement, Symbol, SymbolPath, TypePath,
    Value,
};
use rue_lint::FieldRead;
use rue_parser::SyntaxToken;
use rue_types::{Struct, Type, TypeId, Union};

use crate::{Compiler, GetTextRange};

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum Field<'a> {
    Named(&'a str),
    First,
    Rest,
}

#[derive(Debug, Clone)]
pub enum FieldResult {
    Value(Value),
    Unknown,
    Error,
}

/// The names of the fields a value of the given type has, for suggesting what an unknown field
/// might have meant: the struct's fields, `first` and `rest` for a pair (or a union that has
/// them), `length` for bytes.
pub fn field_name_candidates(ctx: &mut Compiler, ty: TypeId) -> Vec<String> {
    let ty = rue_types::unwrap_semantic(ctx.types_mut(), ty, true);

    if let Some(structs) = rue_types::extract_structs(ctx.types_mut(), ty) {
        let mut names = Vec::new();

        for strukt in structs {
            for field in &strukt.fields {
                // The discriminant of an enum variant isn't a field that can be named
                if field != rue_types::DISCRIMINANT_FIELD && !names.contains(field) {
                    names.push(field.clone());
                }
            }
        }

        return names;
    }

    let pairs =
        |ctx: &mut Compiler| !rue_types::extract_plain_pairs(ctx.types_mut(), ty).is_empty();

    match ctx.ty(ty).clone() {
        Type::Atom(_) => vec!["length".to_string()],
        Type::Pair(_) => vec!["first".to_string(), "rest".to_string()],
        // A union only has `first` and `rest` if every member is a pair, and not a struct; the
        // problem with the others is narrowing, not spelling
        Type::Union(_) if pairs(ctx) => vec!["first".to_string(), "rest".to_string()],
        _ => Vec::new(),
    }
}

/// The type that declares the fields of a value of the given type, which is what a reference to
/// one of its fields is recorded against, so that it's found from the field's declaration. A struct
/// that's been narrowed or given generic arguments is a copy of the one that was declared, and so
/// is each member of a union of them.
pub fn field_container(ctx: &mut Compiler, ty: TypeId) -> TypeId {
    rue_types::extract_structs(ctx.types_mut(), ty)
        .and_then(|structs| structs.first().map(|ty| ty.semantic))
        .unwrap_or(ty)
}

pub fn compile_pair_fields(
    ctx: &mut Compiler,
    node: &impl GetTextRange,
    expr: &Value,
) -> (Value, Value) {
    let first = compile_field(ctx, expr.clone(), &Field::First);
    let rest = compile_field(ctx, expr.clone(), &Field::Rest);

    let (FieldResult::Value(first), FieldResult::Value(rest)) = (first, rest) else {
        let name = ctx.type_name(expr.ty);
        ctx.diagnostic(node, DiagnosticKind::CannotDestructurePair(name));
        return (ctx.unresolved(), ctx.unresolved());
    };

    (first, rest)
}

pub fn compile_field(ctx: &mut Compiler, expr: Value, name: &Field<'_>) -> FieldResult {
    let ty = rue_types::unwrap_semantic(ctx.types_mut(), expr.ty, true);

    // The value's type as the parts that keep the references of untyped lambda parameters' types,
    // if narrowing saw through them (see `narrowed_with_references`)
    let raw = ctx.with_narrowed_references(expr.ty);

    // Narrowing a field of a struct produces a copy of the struct with a narrower inner type, so
    // the field of a union of these copies is the union of the field in each of them
    if matches!(ctx.ty(ty), Type::Union(_))
        && let Some(structs) = rue_types::extract_structs(ctx.types_mut(), ty)
    {
        // The copies as they were before they were substituted, if they're what the value's type
        // is made of, so that their fields keep the references in them (see `wrapped_at`)
        let structs = raw_structs(ctx, raw).unwrap_or(structs);

        let mut result: Option<Value> = None;
        let mut types = Vec::new();

        for ty in structs {
            match compile_struct_field(ctx, expr.clone(), &ty, name) {
                FieldResult::Value(value) => {
                    if !types.contains(&value.ty) {
                        types.push(value.ty);
                    }
                    result.get_or_insert(value);
                }
                result => return result,
            }
        }

        let mut value = result.expect("there is at least one struct");

        if types.len() > 1 {
            value.ty = ctx.alloc_type(Type::Union(Union::new(types)));
        }

        return FieldResult::Value(value);
    }

    match ctx.ty(ty).clone() {
        Type::Apply(_) | Type::Alias(_) | Type::Ref(_) => unreachable!(),
        // An error has already been reported for the unresolved type
        Type::Unresolved => FieldResult::Value(ctx.unresolved()),
        Type::Generic(_) | Type::Function(_) | Type::Never | Type::Any => FieldResult::Unknown,
        Type::Atom(_) => {
            if let &Field::Named(name) = name
                && name == "length"
            {
                let hir = alloc_field_access(ctx, expr.hir, "length", FieldKind::Length);
                FieldResult::Value(Value::new(hir, ctx.builtins().types.int))
            } else {
                FieldResult::Unknown
            }
        }
        Type::Pair(_) | Type::Union(_) => {
            let pairs = match name {
                // A struct in the union has its own fields, so this only names a part of a pair if
                // all of the types are pairs
                Field::Named(_) => rue_types::extract_plain_pairs(ctx.types_mut(), ty),
                Field::First | Field::Rest => rue_types::extract_pairs(ctx.types_mut(), ty, true),
            };

            match name {
                Field::Named("first") | Field::First if !pairs.is_empty() => {
                    let hir = alloc_field_access(
                        ctx,
                        expr.hir,
                        "first",
                        FieldKind::Path(vec![TypePath::First]),
                    );

                    let first = if pairs.len() == 1 {
                        wrapped_at(ctx, raw, &[TypePath::First]).unwrap_or(pairs[0].first)
                    } else if let Some(first) = wrapped_union_at(ctx, raw, TypePath::First) {
                        first
                    } else {
                        ctx.alloc_type(Type::Union(Union::new(
                            pairs.iter().map(|pair| pair.first).collect(),
                        )))
                    };

                    let mut value = Value::new(hir, first);

                    if let Some(mut reference) = expr.reference {
                        reference.path.push(TypePath::First);
                        value = value.with_reference(reference);
                    }

                    FieldResult::Value(value)
                }
                Field::Named("rest") | Field::Rest if !pairs.is_empty() => {
                    let hir = alloc_field_access(
                        ctx,
                        expr.hir,
                        "rest",
                        FieldKind::Path(vec![TypePath::Rest]),
                    );

                    let rest = if pairs.len() == 1 {
                        wrapped_at(ctx, raw, &[TypePath::Rest]).unwrap_or(pairs[0].rest)
                    } else if let Some(rest) = wrapped_union_at(ctx, raw, TypePath::Rest) {
                        rest
                    } else {
                        ctx.alloc_type(Type::Union(Union::new(
                            pairs.iter().map(|pair| pair.rest).collect(),
                        )))
                    };

                    let mut value = Value::new(hir, rest);

                    if let Some(mut reference) = expr.reference {
                        reference.path.push(TypePath::Rest);
                        value = value.with_reference(reference);
                    }

                    FieldResult::Value(value)
                }
                _ => FieldResult::Unknown,
            }
        }
        Type::Struct(ty) => {
            // The struct as it was before it was substituted, so that its fields keep the
            // references in it (see `wrapped_at`)
            let raw = unwrap_raw(ctx, raw);
            let ty = match ctx.ty(raw) {
                Type::Struct(raw_struct) if keeps_reference(ctx, raw) => raw_struct.clone(),
                _ => ty,
            };

            compile_struct_field(ctx, expr, &ty, name)
        }
    }
}

/// Reports a field that a value of the given type doesn't have. The fields that are already written
/// in the same pattern aren't suggested, since applying the suggestion would repeat one.
pub fn report_unknown_field(
    ctx: &mut Compiler,
    name: &SyntaxToken,
    ty: TypeId,
    written_fields: &[String],
) {
    let count = ctx.diagnostic_count();
    let type_name = ctx.type_name(ty);

    let candidates = rue_diagnostic::closest_matches(
        name.text(),
        field_name_candidates(ctx, ty)
            .into_iter()
            .filter(|field| !written_fields.contains(field)),
        rue_diagnostic::MAX_CANDIDATES,
    );

    ctx.diagnostic(
        name,
        DiagnosticKind::UnknownField(name.text().to_string(), type_name),
    )
    .candidates = candidates;

    // It would be a part of the pair, if there wasn't a struct in the union
    let semantic = rue_types::unwrap_semantic(ctx.types_mut(), ty, true);

    if matches!(name.text(), "first" | "rest")
        && matches!(ctx.ty(semantic), Type::Union(_))
        && !rue_types::extract_pairs(ctx.types_mut(), semantic, true).is_empty()
        && rue_types::extract_structs(ctx.types_mut(), semantic).is_none()
    {
        let note = Note::new(
            "This union has a struct in it, so narrow the value to one of its types first, or use a pair pattern like `(first, rest)` to take apart the pair that it's compiled to",
        );

        for diagnostic in ctx.diagnostics_since_mut(count) {
            diagnostic.notes.push(note.clone());
        }
    }
}

fn compile_struct_field(
    ctx: &mut Compiler,
    expr: Value,
    ty: &Struct,
    name: &Field<'_>,
) -> FieldResult {
    let &Field::Named(name) = name else {
        return FieldResult::Unknown;
    };

    let Some(index) = ty.fields.get_index_of(name) else {
        return FieldResult::Unknown;
    };

    if let Some(struct_name) = &ty.name {
        ctx.lint_sites_mut().field_reads.push(FieldRead {
            struct_name: struct_name.clone(),
            field: name.to_string(),
        });
    }

    // The struct's underlying type couldn't be resolved (for example, because its declaration was
    // rejected), which has already been reported
    if ctx.is_unresolved(ty.inner) {
        return FieldResult::Value(ctx.unresolved());
    }

    let path = ty
        .shape()
        .path(index)
        .expect("every field is in the struct's shape");

    let Some(field_type) = rue_types::type_at_path(ctx.types_mut(), ty.inner, &path) else {
        return FieldResult::Error;
    };

    let reference = expr.reference.map(|mut reference| {
        reference.path.extend(&path);
        reference
    });

    // The field's type in the struct's type as it was before it was substituted, if that's the
    // struct given, which the references are in
    let field_type = wrapped_at(ctx, ty.inner, &path).unwrap_or(field_type);
    let hir = alloc_field_access(ctx, expr.hir, name, FieldKind::Path(path));
    let mut value = Value::new(hir, field_type);

    if let Some(reference) = reference {
        value = value.with_reference(reference);
    }

    FieldResult::Value(value)
}

/// A value that's read more than once, such as by each arm of a `match` or for each field that's
/// copied from it (see [`bind_unless_path`]).
#[derive(Debug, Clone)]
pub struct BoundValue {
    /// The value, which is a reference to what it's bound to if it isn't a path.
    pub value: Value,
    /// What's narrowed when the value is checked: the path the value is, or that the block it is
    /// ends in, and otherwise its binding.
    pub reference: SymbolPath,
    /// The statement that binds the value, if it isn't a path. It goes before whatever reads the
    /// value, in the same block.
    pub statement: Option<Statement>,
}

/// Makes a value safe to read more than once. A path (a symbol, or the fields of one) is read as
/// it is, and anything else is bound to an unnamed binding first, so that it's only evaluated
/// once however many times it's read. The binding is at the given location.
///
/// A block that ends in a path has the path's reference, so that the path is narrowed when the
/// block is checked, but its statements are evaluated each time it's read, so it's bound too.
pub fn bind_unless_path(ctx: &mut Compiler, value: Value, srcloc: SrcLoc) -> BoundValue {
    if let Some(reference) = value.reference.clone()
        && ctx.path_symbol(value.hir).is_some()
    {
        return BoundValue {
            value,
            reference,
            statement: None,
        };
    }

    let symbol = ctx.alloc_symbol(Symbol::Binding(BindingSymbol {
        name: None,
        value: value.clone(),
        inline: false,
    }));
    let binding = SymbolPath::new(symbol, vec![]);

    BoundValue {
        value: Value::new(ctx.alloc_hir(Hir::Reference(symbol)), value.ty)
            .with_reference(binding.clone()),
        // The binding can't be named, so narrowing it has no effect, but the path that a block
        // ends in can be, and it's the same value
        reference: value.reference.unwrap_or(binding),
        statement: Some(Statement::Let(symbol, srcloc)),
    }
}

pub(crate) fn alloc_field_access(
    ctx: &mut Compiler,
    value: HirId,
    name: &str,
    kind: FieldKind,
) -> HirId {
    ctx.alloc_hir(Hir::FieldAccess(FieldAccess {
        value,
        name: name.to_string(),
        kind,
    }))
}

/// The part of the type at the path, through its pairs, if it keeps a reference that an untyped
/// lambda parameter's type is made of (see `ParameterWrap`), so that the lambda's return type still
/// shows where the parameter flows (#362, step 13e). Substituting the type would see through the
/// reference.
fn wrapped_at(ctx: &Compiler, ty: TypeId, path: &[TypePath]) -> Option<TypeId> {
    let mut ty = ty;

    for step in path {
        let Type::Pair(pair) = ctx.ty(unwrap_raw(ctx, ty)) else {
            return None;
        };

        ty = pair.part(*step);
    }

    keeps_reference(ctx, ty).then_some(ty)
}

/// The union of the parts of the pairs that the type is a union of, as they were before they were
/// substituted, if it's a union of pairs with a reference that an untyped lambda parameter's type
/// is made of in them (see `wrapped_at`).
fn wrapped_union_at(ctx: &mut Compiler, ty: TypeId, step: TypePath) -> Option<TypeId> {
    let parts = raw_members(ctx, ty)?
        .into_iter()
        .map(|member| match ctx.ty(member) {
            Type::Pair(pair) => Some(pair.part(step)),
            _ => None,
        })
        .collect::<Option<Vec<_>>>()?;

    Some(ctx.alloc_type(Type::Union(Union::new(parts))))
}

/// The structs that the type is a union of, as they were before they were substituted, if it's a
/// union of structs with a reference that an untyped lambda parameter's type is made of in them.
fn raw_structs(ctx: &Compiler, ty: TypeId) -> Option<Vec<Struct>> {
    raw_members(ctx, ty)?
        .into_iter()
        .map(|member| match ctx.ty(member) {
            Type::Struct(ty) => Some(ty.clone()),
            _ => None,
        })
        .collect()
}

/// The members of the union the type is, through the aliases and unions in it, as they were before
/// they were substituted, if it has a reference that an untyped lambda parameter's type is made of
/// in it (see `wrapped_at`).
fn raw_members(ctx: &Compiler, ty: TypeId) -> Option<Vec<TypeId>> {
    if !keeps_reference(ctx, ty) {
        return None;
    }

    let Type::Union(union) = ctx.ty(unwrap_raw(ctx, ty)) else {
        return None;
    };

    let mut members = Vec::new();
    let mut stack: Vec<TypeId> = union.types.iter().rev().copied().collect();
    let mut visited = HashSet::new();

    while let Some(member) = stack.pop() {
        let member = unwrap_raw(ctx, member);

        if !visited.insert(member) {
            continue;
        }

        match ctx.ty(member) {
            Type::Union(union) => stack.extend(union.types.iter().rev().copied()),
            _ => members.push(member),
        }
    }

    Some(members)
}

/// Records the type a value of `from` is narrowed to as the parts of it that keep the references
/// that an untyped lambda parameter's type is made of (see `ParameterWrap`), if `narrowed` sees
/// through them. Narrowing substitutes what it narrows, so `list` in the `else` of `if list is nil`
/// with `list: List<A>` would lose `A`'s. The value keeps the narrowed type, so that it's named and
/// inferred from as it would be otherwise, and only its field accesses read the parts (see
/// `Compiler::add_narrowed_reference`), which are the same type.
///
/// `replaced` is `from` narrowed the same way, which keeps the references outside of the parts it
/// narrows, such as the rest of a struct when one of its fields is narrowed. If it doesn't keep any,
/// the parts are the members of `from` that `narrowed` is made of, with a member that's kept whole
/// staying as it is, alias and all. Nothing is recorded unless the parts are the same type as
/// `narrowed` and keep a reference that it doesn't already have.
pub(crate) fn narrowed_with_references(
    ctx: &mut Compiler,
    from: TypeId,
    replaced: TypeId,
    narrowed: TypeId,
) {
    if !keeps_reference(ctx, from) || keeps_reference(ctx, narrowed) {
        return;
    }

    let candidate = if keeps_reference(ctx, replaced) {
        replaced
    } else {
        let mut kept = Vec::new();
        let mut stack = vec![from];
        let mut visited = HashSet::new();

        while let Some(part) = stack.pop() {
            if !visited.insert(part) {
                continue;
            }

            if ctx.is_assignable(part, narrowed) {
                kept.push(part);
            } else if let Type::Union(union) = ctx.ty(unwrap_raw(ctx, part)) {
                stack.extend(union.types.iter().rev().copied());
            }
        }

        match kept.as_slice() {
            [] => return,
            [part] => *part,
            _ => ctx.alloc_type(Type::Union(Union::new(kept))),
        }
    };

    if keeps_reference(ctx, candidate)
        && ctx.is_assignable(candidate, narrowed)
        && ctx.is_assignable(narrowed, candidate)
    {
        ctx.add_narrowed_reference(narrowed, candidate);
    }
}

/// The type that an alias, or a reference that isn't an untyped lambda parameter's (such as where a
/// recursive type refers to itself), stands for, without substituting it, so that the references in
/// it are kept (see `wrapped_at`).
fn unwrap_raw(ctx: &Compiler, ty: TypeId) -> TypeId {
    let mut ty = ty;
    let mut visited = HashSet::new();

    while visited.insert(ty) {
        ty = match ctx.ty(ty) {
            Type::Alias(alias) => alias.inner,
            Type::Ref(inner) if !ctx.is_reported_as_another_type(ty) => *inner,
            _ => break,
        };
    }

    ty
}

/// Whether the type has a reference that an untyped lambda parameter's type is made of in it, through
/// the pairs, unions, structs and aliases it's made of, which are what field accesses reach.
fn keeps_reference(ctx: &Compiler, ty: TypeId) -> bool {
    let mut visited = HashSet::new();
    let mut stack = vec![ty];

    while let Some(ty) = stack.pop() {
        if !visited.insert(ty) {
            continue;
        }

        if ctx.is_reported_as_another_type(ty) {
            return true;
        }

        match ctx.ty(ty) {
            Type::Pair(pair) => stack.extend([pair.first, pair.rest]),
            Type::Union(union) => stack.extend(union.types.iter().copied()),
            Type::Struct(ty) => stack.push(ty.inner),
            Type::Alias(alias) => stack.push(alias.inner),
            &Type::Ref(inner) => stack.push(inner),
            _ => {}
        }
    }

    false
}
