use std::{
    collections::{HashMap, HashSet},
    sync::Arc,
};

use id_arena::{ArenaBehavior, DefaultArenaBehavior};
use indexmap::{IndexMap, IndexSet};
use rue_diagnostic::{Name, SourceKind, SrcLoc};
use rue_lir::ClvmTarget;
use rue_types::{Arena, Type, TypeId};

use crate::{
    ConstantSymbol, FieldAccess, FieldKind, FunctionKind, Hir, HirId, Import, ImportId, ImportUser,
    ModuleSymbol, Scope, ScopeId, Symbol, SymbolId, UnaryOp, Value,
};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Declaration {
    Symbol(SymbolId),
    Type(TypeId),
}

#[derive(Debug, Clone)]
pub struct Test {
    pub name: Option<String>,
    pub path: SourceKind,
    pub symbol: SymbolId,
}

/// Where a [`Database`] was, to go back to with [`Database::restore`] after compiling something
/// that isn't kept (see [`Database::checkpoint`]).
#[derive(Debug, Clone, Copy)]
pub struct DatabaseCheckpoint {
    hir: usize,
    types: usize,
    symbols: usize,
    scopes: usize,
    const_exprs: usize,
    tests: usize,
    relevant_declarations: usize,
}

#[derive(Debug, Default, Clone)]
pub struct Database {
    hir: Arena<Hir>,
    const_exprs: Vec<HirId>,
    hir_types: HashMap<HirId, TypeId>,
    /// Types that nodes are reported as having in place of the ones they were recorded with (see
    /// `Database::report_type_as`).
    reported_types: HashMap<TypeId, TypeId>,
    hir_srclocs: HashMap<HirId, SrcLoc>,
    /// The `&&` and `||` expressions whose right operand doesn't rely on the left one (see
    /// `Database::set_independent_operands`).
    independent_operands: HashSet<HirId>,
    hir_scopes: HashMap<HirId, ScopeId>,
    default_fields: HashMap<TypeId, IndexMap<String, Value>>,
    /// The documentation of each declaration that has any, from its `///` comments, or for the
    /// builtins, from [`crate::builtin_type_documentation`] and
    /// [`crate::builtin_symbol_documentation`].
    documentation: HashMap<Declaration, String>,
    /// The documentation of each field that has any, by the struct or variant it's in and then its
    /// name, so that it can be looked up by the name without making a key.
    field_documentation: HashMap<TypeId, HashMap<String, String>>,
    default_field_uses: HashMap<(TypeId, String), HirId>,
    /// The nodes that take the rest of a list that can have run out (see
    /// `Database::insert_unchecked_list_read`).
    unchecked_list_reads: HashSet<HirId>,
    scopes: Arena<Scope>,
    imports: Arena<Import>,
    symbols: Arena<Symbol>,
    types: Arena<Type>,
    relevant_declarations: IndexSet<Declaration>,
    declared_by: HashMap<Declaration, IndexSet<Declaration>>,
    referenced_by: HashMap<Declaration, IndexSet<Declaration>>,
    relevant_imports: IndexSet<ImportId>,
    /// The declarations referenced through each import, along with where they were referenced.
    import_references: HashMap<ImportId, IndexMap<Declaration, IndexSet<ImportUser>>>,
    /// The bindings each import shares with the import that bound the name (see
    /// [`Database::add_shared_binding`]), as that import, the declaration it bound, and the
    /// declaration this one brings in under the name.
    shared_bindings: HashMap<ImportId, IndexSet<(ImportId, Declaration, Declaration)>>,
    /// The other declarations that a name could refer to, because glob imports bring in different
    /// declarations with it, keyed by the import that the name refers to a declaration through and
    /// that declaration.
    ambiguous_alternatives: IndexMap<(ImportId, Declaration), IndexSet<Declaration>>,
    /// The modules that a path or import goes through a name that could refer to other modules
    /// to, along with those other modules (see [`Database::add_ambiguous_path`]).
    ambiguous_modules: IndexSet<SymbolId>,
    /// The imports whose paths go through a name that could refer to other modules.
    imports_through_ambiguous_names: IndexSet<ImportId>,
    tests: Vec<Test>,
    /// The variants of each enum, in the order they're declared.
    enums: HashMap<TypeId, Vec<TypeId>>,
    /// The enum that each variant, constant of a variant without fields, and namespace of an
    /// enum's variants belongs to.
    enum_members: HashMap<Declaration, TypeId>,
    /// The declarations that references to others are shown as (see
    /// [`Database::reference_target`]).
    reference_targets: HashMap<Declaration, Declaration>,
    /// The constant whose value is the program that each function is compiled to on its own,
    /// which a reference to the function as a value is lowered as, or `None` for a function that
    /// would be in its own program (see [`Database::add_program_constants`]).
    program_constants: HashMap<SymbolId, Option<SymbolId>>,
    /// The functions that are used as values in their own programs (see [`Database::uses_itself`]).
    self_references: HashSet<SymbolId>,
    /// The programs that functions have been compiled to on their own, as serialized CLVM, for
    /// each target, so that each is only compiled once.
    programs: HashMap<(SymbolId, ClvmTarget), Arc<[u8]>>,
}

impl Database {
    pub fn new() -> Self {
        Self::default()
    }

    /// Where the database is, so that what's added after it can be undone with
    /// [`Self::restore`], which takes as long as what was added, not as the database is. The
    /// arenas aren't truncated: the nodes, types, symbols and scopes made since are left in them,
    /// so that anything still holding them can use them, but nothing records them anymore. That's
    /// the types and locations of the nodes, and the declarations among the symbols and types,
    /// which is what the lints and the language server find things through. A reference made since
    /// from one of them to a declaration from before stays, since compiling the same code again
    /// makes it again.
    ///
    /// Every field is named here, so that one added later doesn't compile until it's said how it
    /// goes back (see [`Self::restore`]).
    pub fn checkpoint(&self) -> DatabaseCheckpoint {
        let Self {
            // Only grow, so they go back to where they ended
            const_exprs,
            tests,
            relevant_declarations,
            // Only grow, and are kept on purpose (see `restore`)
            hir,
            scopes,
            imports: _,
            symbols,
            types,
            // Keyed by the nodes, types and symbols made since, which `restore` clears
            hir_types: _,
            reported_types: _,
            hir_srclocs: _,
            independent_operands: _,
            hir_scopes: _,
            unchecked_list_reads: _,
            // Only added to while compiling items and imports, which a lambda's body has none of
            default_fields: _,
            default_field_uses: _,
            documentation: _,
            field_documentation: _,
            enums: _,
            enum_members: _,
            reference_targets: _,
            relevant_imports: _,
            shared_bindings: _,
            ambiguous_alternatives: _,
            // Keyed by the declarations made since, which `restore` clears, or a reference from one
            // of them to a declaration from before, which compiling the same code makes again
            declared_by: _,
            referenced_by: _,
            // A reference through an import from one of the declarations made since, which is
            // made again in the same way, and the imports and modules that paths go through,
            // which are sets that compiling the same code adds the same members to
            import_references: _,
            ambiguous_modules: _,
            imports_through_ambiguous_names: _,
            // Keyed by the symbols made since, which `restore` clears, and the programs compiled
            // from them, which `restore` clears altogether
            program_constants: _,
            self_references: _,
            programs: _,
        } = self;

        DatabaseCheckpoint {
            hir: hir.len(),
            types: types.len(),
            symbols: symbols.len(),
            scopes: scopes.len(),
            const_exprs: const_exprs.len(),
            tests: tests.len(),
            relevant_declarations: relevant_declarations.len(),
        }
    }

    /// Removes the types past the first `len`, so that the next ones take their ids. Unlike with
    /// [`Self::restore`], nothing can use them anymore, including the maps here that are keyed by
    /// types, so this is only for types that were made without being recorded in any of them, such
    /// as to describe another type.
    pub fn truncate_types(&mut self, len: usize) {
        self.types.truncate(len);
    }

    /// Goes back to the checkpoint (see [`Self::checkpoint`]).
    pub fn restore(&mut self, checkpoint: &DatabaseCheckpoint) {
        for hir in self.hirs_since(checkpoint) {
            self.hir_types.remove(&hir);
            self.hir_srclocs.remove(&hir);
            self.hir_scopes.remove(&hir);
            self.independent_operands.remove(&hir);
            self.unchecked_list_reads.remove(&hir);
        }

        let types: Vec<TypeId> = self
            .types
            .iter()
            .skip(checkpoint.types)
            .map(|(id, _)| id)
            .collect();
        for &ty in &types {
            self.reported_types.remove(&ty);
            self.declared_by.remove(&Declaration::Type(ty));
            self.referenced_by.remove(&Declaration::Type(ty));
        }

        let symbols: Vec<SymbolId> = self
            .symbols
            .iter()
            .skip(checkpoint.symbols)
            .map(|(id, _)| id)
            .collect();
        for &symbol in &symbols {
            self.declared_by.remove(&Declaration::Symbol(symbol));
            self.referenced_by.remove(&Declaration::Symbol(symbol));
        }

        let symbols: HashSet<SymbolId> = symbols.into_iter().collect();
        self.program_constants.retain(|function, constant| {
            !symbols.contains(function)
                && constant.is_none_or(|constant| !symbols.contains(&constant))
        });
        self.self_references
            .retain(|function| !symbols.contains(function));
        self.programs.clear();

        self.const_exprs.truncate(checkpoint.const_exprs);
        self.tests.truncate(checkpoint.tests);
        self.relevant_declarations
            .truncate(checkpoint.relevant_declarations);
    }

    /// Sets the documentation of a declaration, which the language server shows with it.
    pub fn set_documentation(&mut self, declaration: Declaration, documentation: String) {
        self.documentation.insert(declaration, documentation);
    }

    /// The documentation of a declaration, if it has any.
    pub fn documentation(&self, declaration: Declaration) -> Option<&str> {
        self.documentation.get(&declaration).map(String::as_str)
    }

    /// Sets the documentation of a field of a struct or enum variant.
    pub fn set_field_documentation(&mut self, ty: TypeId, field: String, documentation: String) {
        self.field_documentation
            .entry(ty)
            .or_default()
            .insert(field, documentation);
    }

    /// The documentation of a field of a struct or enum variant, if it has any.
    pub fn field_documentation(&self, ty: TypeId, field: &str) -> Option<&str> {
        self.field_documentation
            .get(&ty)?
            .get(field)
            .map(String::as_str)
    }

    /// The nodes made since the checkpoint.
    pub fn hirs_since(&self, checkpoint: &DatabaseCheckpoint) -> Vec<HirId> {
        self.hir
            .iter()
            .skip(checkpoint.hir)
            .map(|(id, _)| id)
            .collect()
    }

    /// The scopes made since the checkpoint.
    pub fn scopes_since(&self, checkpoint: &DatabaseCheckpoint) -> Vec<ScopeId> {
        self.scopes
            .iter()
            .skip(checkpoint.scopes)
            .map(|(id, _)| id)
            .collect()
    }

    pub fn alloc_hir(&mut self, hir: Hir) -> HirId {
        let is_const = matches!(&hir, Hir::Const(_));
        let hir = self.hir.alloc(hir);

        if is_const {
            self.const_exprs.push(hir);
        }

        hir
    }

    pub fn hir(&self, id: HirId) -> &Hir {
        &self.hir[id]
    }

    /// The id that the next node to be allocated will have.
    pub fn next_hir_id(&self) -> HirId {
        self.hir.next_id()
    }

    /// The nodes allocated from `start` up to `end`, both of which are from `next_hir_id`.
    pub fn hirs_between(&self, start: HirId, end: HirId) -> impl Iterator<Item = &Hir> {
        let arena = DefaultArenaBehavior::<Hir>::arena_id(start);

        (start.index()..end.index())
            .map(move |index| &self.hir[DefaultArenaBehavior::<Hir>::new_id(arena, index)])
    }

    /// How many symbols have been allocated, which is the index of the next one.
    pub fn symbol_count(&self) -> usize {
        self.symbols.len()
    }

    pub fn hir_mut(&mut self, id: HirId) -> &mut Hir {
        &mut self.hir[id]
    }

    pub fn const_exprs(&self) -> impl Iterator<Item = HirId> + '_ {
        self.const_exprs.iter().copied()
    }

    /// Whether the value is made of literals only, so it's static wherever it's lowered.
    pub fn is_literal_hir(&self, hir: HirId) -> bool {
        match self.hir(hir) {
            Hir::Nil | Hir::String(_) | Hir::Int(_) | Hir::Bool(_) | Hir::Bytes(_) => true,
            Hir::Pair(first, rest) => self.is_literal_hir(*first) && self.is_literal_hir(*rest),
            Hir::Unary(UnaryOp::Plus, hir) | Hir::Cast(hir) => self.is_literal_hir(*hir),
            Hir::List(list) => list.items.iter().all(|&item| self.is_literal_hir(item)),
            Hir::Struct(initializer) => {
                initializer.values().all(|value| self.is_literal_hir(value))
            }
            _ => false,
        }
    }

    /// Records that the node takes the rest of a list other than the first of a `for` expression
    /// over several lists, such as `ys` in `for a in xs, b in ys`, for the loop's call to itself.
    /// The loop ends when the first list does, so nothing checks that this one still has an item
    /// before that.
    pub fn insert_unchecked_list_read(&mut self, hir: HirId) {
        self.unchecked_list_reads.insert(hir);
    }

    /// Whether the node takes the rest of a list that can have run out (see
    /// [`Self::insert_unchecked_list_read`]). That fails if it has, unlike reading any other
    /// value, whose shape is what its type says.
    pub fn is_unchecked_list_read(&self, hir: HirId) -> bool {
        self.unchecked_list_reads.contains(&hir)
    }

    /// Whether the node is the call of a loop to itself with the rest of its lists (see
    /// `FunctionKind::Loop`), which is the result of a `for` expression's fold for the rest of the
    /// list. A binding for it is evaluated once before the body, unless it can be evaluated where
    /// the body refers to it instead, which is decided while lowering.
    pub fn is_loop_rest_call(&self, hir: HirId) -> bool {
        let Hir::FunctionCall(call) = self.hir(hir) else {
            return false;
        };

        let Hir::Reference(function) = self.hir(call.function) else {
            return false;
        };

        let Symbol::Function(function) = self.symbol(*function) else {
            return false;
        };

        // Each argument is the rest of the parameter for its list
        function.kind == FunctionKind::Loop
            && call.args.len() == function.parameters.len()
            && call.args.iter().zip(&function.parameters).all(|(arg, parameter)| {
                matches!(
                    self.hir(*arg),
                    Hir::Unary(UnaryOp::Rest, list)
                        if matches!(self.hir(*list), Hir::Reference(reference) if reference == parameter)
                )
            })
    }

    /// The value inside of any casts, which is what's evaluated at runtime.
    pub fn without_casts(&self, mut hir: HirId) -> HirId {
        while let Hir::Cast(value) = self.hir(hir) {
            hir = *value;
        }
        hir
    }

    /// The symbol that a path is read from, if the node is one: a symbol or the fields of one,
    /// through casts, which have no effect. A path can be read any number of times without
    /// evaluating anything again.
    pub fn path_symbol(&self, hir: HirId) -> Option<SymbolId> {
        self.path(hir).map(|(symbol, _)| symbol)
    }

    /// The symbol that a path is read from (see [`path_symbol`](Self::path_symbol)), and how many
    /// steps into the symbol's value the path is.
    pub fn path(&self, mut hir: HirId) -> Option<(SymbolId, usize)> {
        let mut steps = 0;

        loop {
            hir = match self.hir(hir) {
                Hir::Reference(symbol) => return Some((*symbol, steps)),
                Hir::Cast(value) => *value,
                Hir::FieldAccess(FieldAccess {
                    value,
                    kind: FieldKind::Path(path),
                    ..
                }) => {
                    steps += path.len();
                    *value
                }
                _ => return None,
            };
        }
    }

    /// Records the static type of a HIR node. Each expression compiles to a node of its own,
    /// except for a parenthesized expression, which compiles to the node of the expression inside
    /// of it. It records its type afterward, so the node ends up with the type of the outermost
    /// expression.
    pub fn set_hir_type(&mut self, hir: HirId, ty: TypeId) {
        self.hir_types.insert(hir, ty);
    }

    /// The static type of a HIR node, if it was produced by compiling an expression. Nodes that
    /// the compiler generates in other ways, such as the destructuring of a binding, don't have
    /// one.
    pub fn hir_type(&self, hir: HirId) -> Option<TypeId> {
        let ty = *self.hir_types.get(&hir)?;
        Some(self.reported_types.get(&ty).copied().unwrap_or(ty))
    }

    /// Reports the nodes recorded with the type as having another one instead, which it's the same
    /// type as, such as an untyped lambda parameter that's compiled as a reference of its own to its
    /// type (see `compile_lambda` in `rue-compiler`), so that it's the same type to lints too.
    pub fn report_type_as(&mut self, ty: TypeId, reported: TypeId) {
        self.reported_types.insert(ty, reported);
    }

    /// Whether nodes recorded with the type are reported as having another one (see
    /// `Database::report_type_as`).
    pub fn is_reported_as_another_type(&self, ty: TypeId) -> bool {
        self.reported_types.contains_key(&ty)
    }

    /// Records the location of the source expression that a HIR node was compiled from. Like
    /// [`set_hir_type`](Self::set_hir_type), this is the outermost expression, so the location of
    /// a parenthesized expression includes the parentheses.
    pub fn set_hir_srcloc(&mut self, hir: HirId, srcloc: SrcLoc) {
        self.hir_srclocs.insert(hir, srcloc);
    }

    /// The location of the source expression that a HIR node was compiled from, which is only
    /// available for the same nodes as [`hir_type`](Self::hir_type).
    pub fn hir_srcloc(&self, hir: HirId) -> Option<&SrcLoc> {
        self.hir_srclocs.get(&hir)
    }

    /// Records that the right operand of an `&&` or `||` expression is type checked the same way
    /// whether or not the left operand was evaluated first, since the left operand doesn't narrow
    /// any types for it, other than of values that were already atoms. Otherwise the right
    /// operand can rely on the left one, as `x.first` does in `x is (Int, Int) && x.first == 1`,
    /// and evaluating it on its own could fail.
    pub fn set_independent_operands(&mut self, hir: HirId) {
        self.independent_operands.insert(hir);
    }

    /// Whether the right operand of the `&&` or `||` expression doesn't rely on the left one (see
    /// [`set_independent_operands`](Self::set_independent_operands)).
    pub fn has_independent_operands(&self, hir: HirId) -> bool {
        self.independent_operands.contains(&hir)
    }

    /// Records the scope that the source expression of a HIR node is in, which is used to name
    /// types as they're written there.
    pub fn set_hir_scope(&mut self, hir: HirId, scope: ScopeId) {
        self.hir_scopes.insert(hir, scope);
    }

    /// The scope that the source expression of a HIR node is in, which is only available for the
    /// same nodes as [`hir_type`](Self::hir_type).
    pub fn hir_scope(&self, hir: HirId) -> Option<ScopeId> {
        self.hir_scopes.get(&hir).copied()
    }

    pub fn insert_default_field(&mut self, ty: TypeId, name: String, value: Value) {
        self.default_fields
            .entry(ty)
            .or_default()
            .insert(name, value);
    }

    pub fn default_field(&self, ty: TypeId, name: &str) -> Option<Value> {
        self.default_fields
            .get(&ty)
            .and_then(|fields| fields.get(name).cloned())
    }

    /// Records the constant that an initializer refers to for a field it leaves out, when it
    /// doesn't use the default value itself.
    pub fn insert_default_field_use(&mut self, ty: TypeId, name: String, constant: SymbolId) {
        let hir = self.alloc_hir(Hir::Reference(constant));
        self.default_field_uses.insert((ty, name), hir);
    }

    /// The value an initializer uses for a field it leaves out, which refers to the default
    /// value rather than repeating it, unless it's a literal.
    pub fn default_field_use(&self, ty: TypeId, name: &str) -> Option<Value> {
        let mut value = self.default_field(ty, name)?;

        if let Some(&hir) = self.default_field_uses.get(&(ty, name.to_string())) {
            value.hir = hir;
        }

        Some(value)
    }

    /// The default values of a struct's fields, in the order they were compiled.
    pub fn default_fields(&self, ty: TypeId) -> impl Iterator<Item = (&str, &Value)> {
        self.default_fields
            .get(&ty)
            .into_iter()
            .flatten()
            .map(|(name, value)| (name.as_str(), value))
    }

    /// Records the variants of an enum, which is the union of them.
    pub fn insert_enum(&mut self, ty: TypeId, variants: Vec<TypeId>) {
        self.enums.insert(ty, variants);
    }

    /// The variants of the type, if it's an enum.
    pub fn enum_variants(&self, ty: TypeId) -> Option<&[TypeId]> {
        self.enums.get(&ty).map(Vec::as_slice)
    }

    /// Records that the declaration is a variant of the enum, the constant of one, or the
    /// namespace of its variants.
    pub fn insert_enum_member(&mut self, declaration: Declaration, ty: TypeId) {
        self.enum_members.insert(declaration, ty);
    }

    /// The enum that the declaration is a variant of, the constant of a variant of, or the
    /// namespace of the variants of.
    pub fn enum_of(&self, declaration: Declaration) -> Option<TypeId> {
        self.enum_members.get(&declaration).copied()
    }

    /// Shows references to the declaration as references to the target instead.
    pub fn insert_reference_target(&mut self, declaration: Declaration, target: Declaration) {
        self.reference_targets.insert(declaration, target);
    }

    /// The declaration that a reference to the declaration is shown as by the language server.
    /// The namespace of an enum's variants is the enum, and the constant of a variant without
    /// fields is the variant, so that each of them has one declaration and one set of references.
    pub fn reference_target(&self, declaration: Declaration) -> Declaration {
        self.reference_targets
            .get(&declaration)
            .copied()
            .unwrap_or(declaration)
    }

    pub fn alloc_scope(&mut self, scope: Scope) -> ScopeId {
        self.scopes.alloc(scope)
    }

    pub fn scope(&self, id: ScopeId) -> &Scope {
        &self.scopes[id]
    }

    pub fn scope_mut(&mut self, id: ScopeId) -> &mut Scope {
        &mut self.scopes[id]
    }

    pub fn alloc_import(&mut self, import: Import) -> ImportId {
        self.imports.alloc(import)
    }

    pub fn import(&self, id: ImportId) -> &Import {
        &self.imports[id]
    }

    pub fn import_mut(&mut self, id: ImportId) -> &mut Import {
        &mut self.imports[id]
    }

    pub fn alloc_symbol(&mut self, symbol: Symbol) -> SymbolId {
        self.symbols.alloc(symbol)
    }

    pub fn symbol(&self, id: SymbolId) -> &Symbol {
        &self.symbols[id]
    }

    pub fn symbol_mut(&mut self, id: SymbolId) -> &mut Symbol {
        &mut self.symbols[id]
    }

    /// Gives each function that can be the value of its own program a constant whose value is
    /// that program, if it hasn't been decided yet (see [`crate::program_value`]). A reference to
    /// the function as a value is lowered as a reference to the constant, so that a program that
    /// uses it more than once binds it once, like any other constant. A function that's declared
    /// later can't be referenced by one that's already been decided, so the decisions stay.
    pub fn add_program_constants(&mut self) {
        let types: IndexMap<SymbolId, TypeId> = self
            .symbols
            .iter()
            .filter_map(|(id, symbol)| match symbol {
                Symbol::Function(function)
                    if !self.program_constants.contains_key(&id)
                        && crate::program_value::is_candidate(self, id) =>
                {
                    Some((id, function.ty))
                }
                _ => None,
            })
            .collect();
        let candidates: Vec<SymbolId> = types.keys().copied().collect();

        for value in crate::program_value::decide_program_values(self, &candidates) {
            let function = value.symbol;
            let constant = value.is_program.then(|| {
                let ty = types[&function];
                let hir = self.alloc_hir(Hir::Program(function));
                self.alloc_symbol(Symbol::Constant(ConstantSymbol {
                    name: None,
                    value: Value::new(hir, ty),
                    inline: false,
                }))
            });

            self.program_constants.insert(function, constant);

            if value.uses_itself {
                self.self_references.insert(function);
            }
        }
    }

    /// The constant whose value is the program that the function is compiled to on its own, if
    /// it has one (see [`Self::add_program_constants`]).
    pub fn program_constant(&self, function: SymbolId) -> Option<SymbolId> {
        self.program_constants.get(&function).copied().flatten()
    }

    /// Whether the function's own program uses it as a value, and so refers to itself through the
    /// environment (see [`Self::add_program_constants`]). What's only in a debug build isn't a
    /// part of that program.
    pub fn uses_itself(&self, function: SymbolId) -> bool {
        self.self_references.contains(&function)
    }

    /// Whether there are any functions that use themselves as values (see [`Self::uses_itself`]).
    pub fn has_self_references(&self) -> bool {
        !self.self_references.is_empty()
    }

    /// The program that the function was compiled to on its own for the target, as serialized
    /// CLVM, if it has been.
    pub fn program(&self, function: SymbolId, target: ClvmTarget) -> Option<Arc<[u8]>> {
        self.programs.get(&(function, target)).cloned()
    }

    pub fn set_program(&mut self, function: SymbolId, target: ClvmTarget, program: Arc<[u8]>) {
        self.programs.insert((function, target), program);
    }

    pub fn module(&self, id: SymbolId) -> &ModuleSymbol {
        match self.symbol(id) {
            Symbol::Module(module) => module,
            _ => unreachable!(),
        }
    }

    pub fn module_mut(&mut self, id: SymbolId) -> &mut ModuleSymbol {
        match self.symbol_mut(id) {
            Symbol::Module(module) => module,
            _ => unreachable!(),
        }
    }

    pub fn alloc_type(&mut self, ty: Type) -> TypeId {
        self.types.alloc(ty)
    }

    pub fn ty(&self, id: TypeId) -> &Type {
        &self.types[id]
    }

    /// The name that a declaration is declared with, if it's an item with a name that's written in
    /// the source (rather than a builtin, a parameter, or a type with no name).
    pub fn declaration_name(&self, declaration: Declaration) -> Option<Name> {
        match declaration {
            Declaration::Symbol(symbol) => match self.symbol(symbol) {
                Symbol::Function(_)
                | Symbol::Constant(_)
                | Symbol::Binding(_)
                | Symbol::Module(_) => self.symbol(symbol).name(),
                Symbol::Unresolved | Symbol::Builtin(_) | Symbol::Parameter(_) => None,
            },
            Declaration::Type(ty) => match self.ty(ty) {
                Type::Struct(ty) => ty.name.clone(),
                Type::Alias(ty) => ty.name.clone(),
                Type::Generic(ty) => ty.name.clone(),
                Type::Unresolved
                | Type::Any
                | Type::Never
                | Type::Ref(_)
                | Type::Atom(_)
                | Type::Pair(_)
                | Type::Function(_)
                | Type::Apply(_)
                | Type::Union(_) => None,
            },
        }
    }

    pub fn ty_mut(&mut self, id: TypeId) -> &mut Type {
        &mut self.types[id]
    }

    pub fn types(&self) -> &Arena<Type> {
        &self.types
    }

    /// The name of a type as seen from the given scope, which falls back to the structure of the
    /// type if it isn't named in that scope or any of its parents.
    pub fn type_name_in(&mut self, scope: ScopeId, ty: TypeId) -> String {
        let mut current = Some(scope);

        while let Some(scope) = current {
            if let Some(name) = self.scope(scope).type_name(ty) {
                return name.to_string();
            }
            current = self.scope(scope).parent();
        }

        rue_types::stringify(&mut self.types, ty)
    }

    pub fn types_mut(&mut self) -> &mut Arena<Type> {
        &mut self.types
    }

    pub fn add_relevant_declaration(&mut self, declaration: Declaration) {
        self.relevant_declarations.insert(declaration);
    }

    pub fn relevant_declarations(&self) -> impl Iterator<Item = Declaration> {
        self.relevant_declarations.iter().copied()
    }

    pub fn add_reference(&mut self, outer: Declaration, inner: Declaration) {
        self.referenced_by.entry(inner).or_default().insert(outer);
    }

    pub fn add_declaration(&mut self, outer: Declaration, inner: Declaration) {
        self.declared_by.entry(inner).or_default().insert(outer);
    }

    pub fn reference_parents(&self, declaration: Declaration) -> Vec<Declaration> {
        self.referenced_by
            .get(&declaration)
            .cloned()
            .unwrap_or_default()
            .into_iter()
            .collect()
    }

    pub fn declaration_parents(&self, declaration: Declaration) -> Vec<Declaration> {
        self.declared_by
            .get(&declaration)
            .cloned()
            .unwrap_or_default()
            .into_iter()
            .collect()
    }

    pub fn add_relevant_import(&mut self, import: ImportId) {
        self.relevant_imports.insert(import);
    }

    pub fn relevant_imports(&self) -> impl Iterator<Item = ImportId> {
        self.relevant_imports.iter().copied()
    }

    pub fn add_import_reference(
        &mut self,
        import: ImportId,
        declaration: Declaration,
        user: ImportUser,
    ) {
        self.import_references
            .entry(import)
            .or_default()
            .entry(declaration)
            .or_default()
            .insert(user);
    }

    /// Where a declaration was referenced through the import itself, not including the references
    /// through a binding it shares.
    pub fn import_users(
        &self,
        import: ImportId,
        declaration: Declaration,
    ) -> impl Iterator<Item = ImportUser> + '_ {
        self.import_references
            .get(&import)
            .and_then(|references| references.get(&declaration))
            .into_iter()
            .flatten()
            .copied()
    }

    /// Records that an import brings a declaration in under a name that another import of the same
    /// kind bound (glob imports, which may bring in different declarations, or named imports of
    /// the same declaration), so that a reference through the binding is a reference through both
    /// of them, whichever bound the name. Returns whether it wasn't already recorded.
    pub fn add_shared_binding(
        &mut self,
        bound_by: ImportId,
        bound: Declaration,
        import: ImportId,
        declaration: Declaration,
    ) -> bool {
        self.shared_bindings
            .entry(import)
            .or_default()
            .insert((bound_by, bound, declaration))
    }

    /// The declarations referenced through the import, including through a binding it shares.
    pub fn import_references(&self, import: ImportId) -> Vec<Declaration> {
        self.import_uses(import)
            .map(|(declaration, _)| declaration)
            .collect::<IndexSet<_>>()
            .into_iter()
            .collect()
    }

    /// The declarations referenced through the import, along with where they were referenced,
    /// including the references through a binding it shares, as references to the declaration
    /// that it brings in under the name.
    pub fn import_uses(
        &self,
        import: ImportId,
    ) -> impl Iterator<Item = (Declaration, ImportUser)> + '_ {
        let own = self
            .import_references
            .get(&import)
            .into_iter()
            .flatten()
            .flat_map(|(&declaration, users)| users.iter().map(move |&user| (declaration, user)));

        let shared = self
            .shared_bindings
            .get(&import)
            .into_iter()
            .flatten()
            .flat_map(|&(bound_by, bound, declaration)| {
                self.import_users(bound_by, bound)
                    .map(move |user| (declaration, user))
            });

        own.chain(shared)
    }

    /// Records that a name that refers to the declaration through the import could also refer to
    /// what a name that refers to another declaration through another import could: that
    /// declaration, and its own alternatives. This is because glob imports bring in different
    /// declarations with the name, here or where it's imported from. Returns whether any of them
    /// weren't already recorded.
    pub fn add_ambiguous_alternatives(
        &mut self,
        import: ImportId,
        declaration: Declaration,
        from: Option<ImportId>,
        from_declaration: Declaration,
    ) -> bool {
        let others = std::iter::once(from_declaration)
            .chain(self.ambiguous_alternatives(from, from_declaration))
            .filter(|&other| other != declaration)
            .collect::<Vec<_>>();

        let mut added = false;

        for other in others {
            added |= self
                .ambiguous_alternatives
                .entry((import, declaration))
                .or_default()
                .insert(other);
        }

        added
    }

    /// The other declarations that a name could refer to, when it refers to the declaration
    /// through the import.
    pub fn ambiguous_alternatives(
        &self,
        import: Option<ImportId>,
        declaration: Declaration,
    ) -> impl Iterator<Item = Declaration> + '_ {
        import
            .and_then(|import| self.ambiguous_alternatives.get(&(import, declaration)))
            .into_iter()
            .flatten()
            .copied()
    }

    /// Records that a path or import goes through a module name that refers to the module through
    /// the import, if the name could refer to other modules too, because glob imports bring in
    /// different modules with it. Which of them it's bound to depends on the order the imports are
    /// resolved in, and so on module names, so each of them counts as one whose members could be
    /// used, along with what's in the modules inside of them. Returns whether it's ambiguous.
    pub fn add_ambiguous_path(&mut self, import: Option<ImportId>, module: Declaration) -> bool {
        let modules = std::iter::once(module)
            .chain(self.ambiguous_alternatives(import, module))
            .filter_map(|module| match module {
                Declaration::Symbol(symbol) => Some(symbol),
                Declaration::Type(_) => None,
            })
            .collect::<Vec<_>>();

        if modules.len() < 2 {
            return false;
        }

        self.ambiguous_modules.extend(modules);
        true
    }

    /// The modules that a path or import goes through an ambiguous name to (see
    /// [`Database::add_ambiguous_path`]).
    pub fn ambiguous_modules(&self) -> impl Iterator<Item = SymbolId> + '_ {
        self.ambiguous_modules.iter().copied()
    }

    /// Records that an import's path goes through a name that could refer to other modules, so
    /// it's used either way (see [`Database::add_ambiguous_path`]).
    pub fn add_import_through_ambiguous_name(&mut self, import: ImportId) {
        self.imports_through_ambiguous_names.insert(import);
    }

    /// Whether an import's path goes through a name that could refer to other modules.
    pub fn is_import_through_ambiguous_name(&self, import: ImportId) -> bool {
        self.imports_through_ambiguous_names.contains(&import)
    }

    /// Every name that could refer to other declarations, as the import it refers to a
    /// declaration through and that declaration, along with the other declarations.
    pub fn ambiguous_bindings(
        &self,
    ) -> impl Iterator<Item = (ImportId, Declaration, &IndexSet<Declaration>)> {
        self.ambiguous_alternatives
            .iter()
            .map(|(&(import, declaration), others)| (import, declaration, others))
    }

    pub fn add_test(&mut self, test: Test) {
        self.tests.push(test);
    }

    pub fn tests(&self) -> impl Iterator<Item = &Test> {
        self.tests.iter()
    }

    pub fn debug_symbol(&self, id: SymbolId) -> String {
        let name = self.symbol(id).name();

        if let Some(name) = name {
            format!("{}<{}>", name.text(), id.index())
        } else {
            format!("<{}>", id.index())
        }
    }

    pub fn debug_hir(&self, id: HirId) -> String {
        match self.hir(id) {
            Hir::Unresolved => "{unknown}".to_string(),
            Hir::Nil => "nil".to_string(),
            Hir::String(value) => format!("\"{value}\""),
            Hir::Int(value) => format!("{value}"),
            Hir::Bytes(value) => {
                if value.is_empty() {
                    "nil".to_string()
                } else {
                    format!("0x{}", hex::encode(value))
                }
            }
            Hir::Bool(value) => format!("{value}"),
            Hir::Pair(first, rest) => {
                format!("({}, {})", self.debug_hir(*first), self.debug_hir(*rest))
            }
            Hir::List(list) => format!(
                "[{}]",
                list.items
                    .iter()
                    .enumerate()
                    .map(|(i, item)| {
                        let item = self.debug_hir(*item);

                        if i == list.items.len() - 1 && !list.nil_terminated {
                            format!("...{item}")
                        } else {
                            item
                        }
                    })
                    .collect::<Vec<_>>()
                    .join(", ")
            ),
            Hir::Struct(initializer) => format!(
                "{{ {} }}",
                initializer
                    .fields
                    .iter()
                    .map(|field| format!("{}: {}", field.name, self.debug_hir(field.value)))
                    .chain(
                        initializer
                            .tail_value()
                            .map(|tail| format!("...{}", self.debug_hir(tail)))
                    )
                    .collect::<Vec<_>>()
                    .join(", ")
            ),
            Hir::FieldAccess(access) => format!("{}.{}", self.debug_hir(access.value), access.name),
            Hir::Cast(value) => format!("({} as _)", self.debug_hir(*value)),
            Hir::Guard(guard) => format!("({} is _)", self.debug_hir(guard.value)),
            Hir::Const(expr) => format!("const {{ {} }}", self.debug_hir(expr.value)),
            Hir::Reference(symbol) => self.debug_symbol(*symbol),
            Hir::Block(block) => block
                .body
                .map_or("{empty}".to_string(), |body| self.debug_hir(body)),
            Hir::Lambda(lambda) => self.debug_symbol(*lambda),
            Hir::Program(function) => format!("program {}", self.debug_symbol(*function)),
            Hir::If(condition, then, else_, inline) => format!(
                "{}if {} {{ {} }} else {{ {} }}",
                if *inline { "inline " } else { "" },
                self.debug_hir(*condition),
                self.debug_hir(*then),
                self.debug_hir(*else_)
            ),
            Hir::FunctionCall(call) => format!(
                "{}({})",
                self.debug_hir(call.function),
                call.args
                    .iter()
                    .enumerate()
                    .map(|(i, arg)| {
                        let arg = self.debug_hir(*arg);

                        if i == call.args.len() - 1 && !call.nil_terminated {
                            format!("...{arg}")
                        } else {
                            arg
                        }
                    })
                    .collect::<Vec<_>>()
                    .join(", ")
            ),
            Hir::Unary(op, hir) => format!("({op} {})", self.debug_hir(*hir)),
            Hir::Binary(op, left, right) => {
                format!(
                    "({} {} {})",
                    self.debug_hir(*left),
                    op,
                    self.debug_hir(*right)
                )
            }
            Hir::CoinId(parent, puzzle, amount) => {
                format!(
                    "coinid({}, {}, {})",
                    self.debug_hir(*parent),
                    self.debug_hir(*puzzle),
                    self.debug_hir(*amount)
                )
            }
            Hir::Substr(hir, start, end) => {
                if let Some(end) = end {
                    format!(
                        "{}[{}..{}]",
                        self.debug_hir(*hir),
                        self.debug_hir(*start),
                        self.debug_hir(*end)
                    )
                } else {
                    format!("{}[{}..]", self.debug_hir(*hir), self.debug_hir(*start))
                }
            }
            Hir::G1Map(data, dst) => {
                if let Some(dst) = dst {
                    format!(
                        "g1_map({}, {})",
                        self.debug_hir(*data),
                        self.debug_hir(*dst)
                    )
                } else {
                    format!("g1_map({})", self.debug_hir(*data))
                }
            }
            Hir::G2Map(data, dst) => {
                if let Some(dst) = dst {
                    format!(
                        "g2_map({}, {})",
                        self.debug_hir(*data),
                        self.debug_hir(*dst)
                    )
                } else {
                    format!("g2_map({})", self.debug_hir(*data))
                }
            }
            Hir::Modpow(base, exponent, modulus) => {
                format!(
                    "modpow({}, {}, {})",
                    self.debug_hir(*base),
                    self.debug_hir(*exponent),
                    self.debug_hir(*modulus)
                )
            }
            Hir::BlsPairingIdentity(args) => {
                format!(
                    "bls_pairing_identity({})",
                    args.iter()
                        .map(|arg| self.debug_hir(*arg))
                        .collect::<Vec<_>>()
                        .join(", ")
                )
            }
            Hir::BlsVerify(sig, args) => {
                format!(
                    "bls_verify({}, {})",
                    self.debug_hir(*sig),
                    args.iter()
                        .map(|arg| self.debug_hir(*arg))
                        .collect::<Vec<_>>()
                        .join(", ")
                )
            }
            Hir::Secp256K1Verify(sig, pk, msg) => {
                format!(
                    "secp256k1_verify({}, {}, {})",
                    self.debug_hir(*sig),
                    self.debug_hir(*pk),
                    self.debug_hir(*msg)
                )
            }
            Hir::Secp256R1Verify(sig, pk, msg) => {
                format!(
                    "secp256r1_verify({}, {}, {})",
                    self.debug_hir(*sig),
                    self.debug_hir(*pk),
                    self.debug_hir(*msg)
                )
            }
            Hir::Keccak256Verify(value, hash) => {
                format!(
                    "keccak256_verify({}, {})",
                    self.debug_hir(*value),
                    self.debug_hir(*hash)
                )
            }
            Hir::InfinityG1 => "INFINITY_G1".to_string(),
            Hir::InfinityG2 => "INFINITY_G2".to_string(),
            Hir::ClvmOp(op, args) => {
                format!("{:?}({})", op, self.debug_hir(*args))
            }
        }
    }
}
