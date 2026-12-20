use std::collections::hash_map::Entry;
use std::collections::{HashMap, HashSet};

use floc_ast::{Expression, FunctionCall, Identifier, Program, Statement, TypeKind};
use floc_span::Span;

pub type SymbolId = usize;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum SymbolKind {
    Variable,
    Parameter,
    Function,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RefKind {
    Decl,
    Read,
    Write,
}

#[derive(Debug)]
pub struct Param {
    pub name: String,
    pub ty: TypeKind,
}

#[derive(Debug)]
pub struct Decl {
    pub name_span: Span,
    pub full_span: Span,
    /// Variable type, or return type for functions.
    pub ty: TypeKind,
    pub params: Vec<Param>,
}

#[derive(Debug)]
pub struct Symbol {
    pub name: String,
    pub kind: SymbolKind,
    /// `None` for names used without being declared.
    pub decl: Option<Decl>,
    /// The function a parameter or local variable belongs to.
    pub parent: Option<SymbolId>,
}

#[derive(Debug)]
pub struct Occurrence {
    pub symbol: SymbolId,
    pub span: Span,
    pub kind: RefKind,
}

/// Every symbol of a program and every occurrence of their names. Scoping
/// mirrors the analyzer: functions are global, each function body is one scope
/// shared with its arguments, and `si`/`tantque` bodies nest.
#[derive(Debug, Default)]
pub struct SymbolIndex {
    symbols: Vec<Symbol>,
    /// Sorted by span; identifier spans never overlap.
    occurrences: Vec<Occurrence>,
    functions: Vec<SymbolId>,
    /// Declarations of a name already visible, which the analyzer rejects.
    collisions: usize,
}

struct Rename {
    spans: HashSet<Span>,
    name: String,
}

impl SymbolIndex {
    #[must_use]
    pub fn build(program: &Program) -> Self {
        Self::build_with(program, None)
    }

    fn build_with(program: &Program, rename: Option<Rename>) -> Self {
        let mut collector = Collector {
            rename,
            ..Collector::default()
        };
        collector.walk_program(program);

        let mut index = collector.index;
        index.occurrences.sort_by_key(|o| o.span.start);
        index
    }

    /// Whether renaming `id` to `new_name` keeps every occurrence bound as
    /// before, without introducing a redeclaration.
    #[must_use]
    pub fn can_rename(&self, program: &Program, id: SymbolId, new_name: &str) -> bool {
        let rename = Rename {
            spans: self.occurrences_of(id).map(|o| o.span).collect(),
            name: new_name.to_string(),
        };
        let renamed = Self::build_with(program, Some(rename));
        if renamed.collisions > self.collisions {
            return false;
        }

        let mut old_to_new = HashMap::new();
        let mut new_to_old = HashMap::new();
        self.occurrences
            .iter()
            .zip(&renamed.occurrences)
            .all(|(old, new)| {
                *old_to_new.entry(old.symbol).or_insert(new.symbol) == new.symbol
                    && *new_to_old.entry(new.symbol).or_insert(old.symbol) == old.symbol
            })
    }

    pub fn symbols(&self) -> impl Iterator<Item = (SymbolId, &Symbol)> {
        self.symbols.iter().enumerate()
    }

    #[must_use]
    pub fn symbol(&self, id: SymbolId) -> &Symbol {
        &self.symbols[id]
    }

    #[must_use]
    pub fn occurrence_at(&self, offset: usize) -> Option<&Occurrence> {
        let i = self.occurrences.partition_point(|o| o.span.end < offset);
        self.occurrences.get(i).filter(|o| o.span.contains(offset))
    }

    #[must_use]
    pub fn symbol_at(&self, offset: usize) -> Option<&Symbol> {
        self.occurrence_at(offset).map(|o| self.symbol(o.symbol))
    }

    pub fn occurrences_of(&self, id: SymbolId) -> impl Iterator<Item = &Occurrence> {
        self.occurrences.iter().filter(move |o| o.symbol == id)
    }

    /// Declared functions in source order; a redeclaration is not listed.
    pub fn functions(&self) -> impl Iterator<Item = &Symbol> {
        self.functions.iter().map(|&id| self.symbol(id))
    }
}

#[derive(Default)]
struct Collector {
    index: SymbolIndex,
    functions: HashMap<String, SymbolId>,
    scopes: Vec<HashMap<String, SymbolId>>,
    unresolved: HashMap<(SymbolKind, String), SymbolId>,
    current_function: Option<SymbolId>,
    rename: Option<Rename>,
}

impl Collector {
    fn name(&self, ident: &Identifier) -> String {
        match &self.rename {
            Some(rename) if rename.spans.contains(&ident.span) => rename.name.clone(),
            _ => ident.ident.clone(),
        }
    }

    fn push_symbol(&mut self, name: String, kind: SymbolKind, decl: Option<Decl>) -> SymbolId {
        let parent = match kind {
            SymbolKind::Function => None,
            _ => self.current_function.filter(|_| decl.is_some()),
        };
        self.index.symbols.push(Symbol {
            name,
            kind,
            decl,
            parent,
        });
        self.index.symbols.len() - 1
    }

    fn occur(&mut self, symbol: SymbolId, span: Span, kind: RefKind) {
        self.index
            .occurrences
            .push(Occurrence { symbol, span, kind });
    }

    fn declare(&mut self, ident: &Identifier, kind: SymbolKind, ty: &TypeKind, full_span: Span) {
        let decl = Decl {
            name_span: ident.span,
            full_span,
            ty: ty.clone(),
            params: Vec::new(),
        };
        let name = self.name(ident);
        if self.scopes.iter().any(|scope| scope.contains_key(&name)) {
            self.index.collisions += 1;
        }
        let id = self.push_symbol(name.clone(), kind, Some(decl));
        self.scopes.last_mut().unwrap().insert(name, id);
        self.occur(id, ident.span, RefKind::Decl);
    }

    fn resolve(&mut self, kind: SymbolKind, name: &str) -> SymbolId {
        let found = match kind {
            SymbolKind::Function => self.functions.get(name),
            _ => self.scopes.iter().rev().find_map(|scope| scope.get(name)),
        };
        if let Some(&id) = found {
            return id;
        }

        // Undeclared names are grouped by name so identical typos still match.
        let key = (kind, name.to_string());
        if let Some(&id) = self.unresolved.get(&key) {
            return id;
        }
        let id = self.push_symbol(name.to_string(), kind, None);
        self.unresolved.insert(key, id);
        id
    }

    fn reference(&mut self, ident: &Identifier, symbol_kind: SymbolKind, kind: RefKind) {
        let name = self.name(ident);
        let id = self.resolve(symbol_kind, &name);
        self.occur(id, ident.span, kind);
    }

    fn walk_program(&mut self, program: &Program) {
        let mut function_ids = Vec::new();
        for func in &program.function_decls {
            let params = func
                .arguments
                .iter()
                .map(|arg| Param {
                    name: self.name(&arg.name),
                    ty: arg.r#type.kind.clone(),
                })
                .collect();
            let decl = Decl {
                name_span: func.name.span,
                full_span: func.span,
                ty: func.return_type.kind.clone(),
                params,
            };
            let name = self.name(&func.name);
            let id = self.push_symbol(name.clone(), SymbolKind::Function, Some(decl));
            match self.functions.entry(name) {
                Entry::Occupied(_) => self.index.collisions += 1,
                Entry::Vacant(entry) => {
                    entry.insert(id);
                    self.index.functions.push(id);
                }
            }
            self.occur(id, func.name.span, RefKind::Decl);
            function_ids.push(id);
        }

        for (func, id) in program.function_decls.iter().zip(function_ids) {
            self.current_function = Some(id);
            self.scopes.push(HashMap::new());
            for arg in &func.arguments {
                self.declare(&arg.name, SymbolKind::Parameter, &arg.r#type.kind, arg.span);
            }
            for stmt in &func.statements {
                self.walk_stmt(stmt);
            }
            self.scopes.pop();
        }

        self.current_function = None;
        self.walk_block(&program.statements);
    }

    fn walk_block(&mut self, stmts: &[Statement]) {
        self.scopes.push(HashMap::new());
        for stmt in stmts {
            self.walk_stmt(stmt);
        }
        self.scopes.pop();
    }

    fn walk_stmt(&mut self, stmt: &Statement) {
        match stmt {
            Statement::Declaration(decl) => {
                // The value is evaluated before the variable enters scope.
                if let Some(value) = &decl.value {
                    self.walk_expr(value);
                }
                self.declare(
                    &decl.variable,
                    SymbolKind::Variable,
                    &decl.r#type.kind,
                    decl.span,
                );
            }
            Statement::Assignment(assign) => {
                self.reference(&assign.variable, SymbolKind::Variable, RefKind::Write);
                self.walk_expr(&assign.value);
            }
            Statement::Write(write) => self.walk_expr(&write.value),
            Statement::Return(ret) => self.walk_expr(&ret.value),
            Statement::While(whil) => {
                self.walk_expr(&whil.condition);
                self.walk_block(&whil.statements);
            }
            Statement::If(if_stmt) => {
                self.walk_expr(&if_stmt.condition);
                self.walk_block(&if_stmt.statements);
                if let Some(else_block) = &if_stmt.statements_else {
                    self.walk_block(else_block);
                }
            }
            Statement::DiscardFunctionCall(fn_call) => self.walk_call(fn_call),
            Statement::Error(_) => {}
        }
    }

    fn walk_call(&mut self, fn_call: &FunctionCall) {
        self.reference(&fn_call.name, SymbolKind::Function, RefKind::Read);
        for arg in &fn_call.arguments {
            self.walk_expr(arg);
        }
    }

    fn walk_expr(&mut self, expr: &Expression) {
        match expr {
            Expression::Variable(ident) => {
                self.reference(ident, SymbolKind::Variable, RefKind::Read);
            }
            Expression::FunctionCall(fn_call) => self.walk_call(fn_call),
            Expression::BinaryOp(bin) => {
                self.walk_expr(&bin.left);
                self.walk_expr(&bin.right);
            }
            Expression::UnaryOp(un) => self.walk_expr(&un.operand),
            Expression::Integer(..)
            | Expression::Boolean(..)
            | Expression::Read(_)
            | Expression::Error(_) => {}
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use miette::NamedSource;

    fn index(source: &str) -> SymbolIndex {
        let program = floc_parser::parse(NamedSource::new("test.flo", source.to_string())).unwrap();
        SymbolIndex::build(&program)
    }

    /// Byte offset of the `nth` (0-based) occurrence of `needle` in `source`.
    fn offset_of(source: &str, needle: &str, nth: usize) -> usize {
        source.match_indices(needle).nth(nth).unwrap().0
    }

    fn refs_at(index: &SymbolIndex, offset: usize) -> Vec<&Occurrence> {
        index
            .occurrence_at(offset)
            .map(|o| index.occurrences_of(o.symbol).collect())
            .unwrap_or_default()
    }

    #[test]
    fn finds_all_uses_of_a_variable() {
        let source = "entier x = 1;\nx = x + 2;\necrire(x);\n";
        let index = index(source);

        let kinds: Vec<_> = refs_at(&index, offset_of(source, "x", 0))
            .iter()
            .map(|o| o.kind)
            .collect();
        assert_eq!(
            kinds,
            [RefKind::Decl, RefKind::Write, RefKind::Read, RefKind::Read]
        );
    }

    #[test]
    fn shadowed_variable_is_a_distinct_symbol() {
        let source =
            "entier x = 1;\ntantque (Vrai) {\n  entier x = 2;\n  ecrire(x);\n}\necrire(x);\n";
        let index = index(source);

        let inner = refs_at(
            &index,
            offset_of(source, "entier x = 2", 0) + "entier ".len(),
        );
        assert_eq!(inner.len(), 2);

        let outer = refs_at(&index, offset_of(source, "x", 0));
        assert_eq!(outer.len(), 2);
    }

    #[test]
    fn same_name_in_different_functions_does_not_merge() {
        let source = "entier f(entier a) { retourner a; }\nentier g(entier a) { retourner a; }\necrire(1);\n";
        let index = index(source);

        assert_eq!(refs_at(&index, offset_of(source, "a", 0)).len(), 2);
    }

    #[test]
    fn function_calls_resolve_to_the_declaration() {
        let source = "entier f(entier a) { retourner a; }\nf(1);\necrire(f(2) + 1);\n";
        let index = index(source);

        let symbol = index.symbol_at(offset_of(source, "f(1)", 0)).unwrap();
        assert_eq!(symbol.kind, SymbolKind::Function);
        let decl = symbol.decl.as_ref().unwrap();
        assert_eq!(decl.name_span.start, offset_of(source, "f", 0));
        assert_eq!(decl.params.len(), 1);
        assert_eq!(decl.params[0].name, "a");

        assert_eq!(refs_at(&index, offset_of(source, "f(2)", 0)).len(), 3);
    }

    #[test]
    fn functions_and_variables_live_in_separate_namespaces() {
        let source = "entier f() { retourner 1; }\nentier f = f();\necrire(f);\n";
        let index = index(source);

        let call = index.symbol_at(offset_of(source, "f()", 1)).unwrap();
        assert_eq!(call.kind, SymbolKind::Function);
        let var = index.symbol_at(offset_of(source, "f);", 0)).unwrap();
        assert_eq!(var.kind, SymbolKind::Variable);
    }

    #[test]
    fn undeclared_names_are_grouped_and_have_no_decl() {
        let source = "ecrire(y);\ny = 2;\n";
        let index = index(source);

        let hits = refs_at(&index, offset_of(source, "y", 0));
        assert_eq!(hits.len(), 2);
        assert!(index.symbol(hits[0].symbol).decl.is_none());
    }

    #[test]
    fn redeclared_function_is_listed_once() {
        let source = "entier f() { retourner 1; }\nentier f() { retourner 2; }\necrire(f());\n";
        let index = index(source);

        assert_eq!(index.functions().count(), 1);
    }

    fn can_rename(source: &str, needle: &str, nth: usize, new_name: &str) -> bool {
        let program = floc_parser::parse(NamedSource::new("test.flo", source.to_string())).unwrap();
        let index = SymbolIndex::build(&program);
        let id = index
            .occurrence_at(offset_of(source, needle, nth))
            .unwrap()
            .symbol;
        index.can_rename(&program, id, new_name)
    }

    #[test]
    fn rename_to_a_fresh_name_is_allowed() {
        let source = "entier x = 1;\nentier y = x;\necrire(y);\n";
        assert!(can_rename(source, "x", 0, "z"));
    }

    #[test]
    fn rename_onto_a_visible_variable_is_refused() {
        // Would redeclare `y` while the first one is still in scope.
        let source = "entier x = 1;\nentier y = 2;\necrire(x + y);\n";
        assert!(!can_rename(source, "y", 0, "x"));
        // Only declared after `x` is last used, but still a redeclaration.
        let source = "entier x = 1;\necrire(x);\nentier y = 2;\necrire(y);\n";
        assert!(!can_rename(source, "y", 0, "x"));
    }

    #[test]
    fn rename_onto_an_outer_variable_from_a_block_is_refused() {
        let source =
            "entier x = 1;\ntantque (Vrai) {\n  entier y = 2;\n  ecrire(y);\n}\necrire(x);\n";
        assert!(!can_rename(source, "y", 0, "x"));
    }

    #[test]
    fn rename_that_captures_an_undeclared_use_is_refused() {
        let source = "entier x = 1;\necrire(x + z);\n";
        assert!(!can_rename(source, "x", 0, "z"));
    }

    #[test]
    fn rename_to_a_name_used_in_a_sibling_block_is_allowed() {
        let source = "si (Vrai) {\n  entier a = 1;\n  ecrire(a);\n} sinon {\n  entier b = 2;\n  ecrire(b);\n}\n";
        assert!(can_rename(source, "b", 0, "a"));
    }

    #[test]
    fn rename_onto_another_function_is_refused() {
        let source = "entier f() { retourner 1; }\nentier g() { retourner 2; }\necrire(f());\n";
        assert!(!can_rename(source, "g", 0, "f"));
        assert!(can_rename(source, "g", 0, "h"));
    }

    #[test]
    fn a_function_and_a_variable_may_share_a_name() {
        let source = "entier f() { retourner 1; }\nentier x = f();\necrire(x);\n";
        assert!(can_rename(source, "x", 0, "f"));
    }

    #[test]
    fn locals_and_parameters_know_their_function() {
        let source =
            "entier f(entier a) { entier b = a; retourner b; }\nentier c = 1;\necrire(c);\n";
        let index = index(source);

        let f = index
            .occurrence_at(offset_of(source, "f", 0))
            .unwrap()
            .symbol;
        for name in ["a", "b"] {
            let symbol = index.symbol_at(offset_of(source, name, 0)).unwrap();
            assert_eq!(symbol.parent, Some(f), "{name}");
        }
        assert_eq!(
            index.symbol_at(offset_of(source, "c", 0)).unwrap().parent,
            None
        );
    }

    #[test]
    fn nothing_found_between_identifiers() {
        let source = "entier x = 1;\n";
        let index = index(source);

        assert!(index.occurrence_at(offset_of(source, "=", 0)).is_none());
    }
}
