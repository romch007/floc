use std::collections::HashMap;

use floc_ast::Statement;
use tower_lsp_server::ls_types::{self as lsp, DocumentSymbol, FoldingRange};

use crate::document::Document;
use crate::index::{Decl, Symbol, SymbolKind};

/// Functions with their parameters and locals as children, then top-level
/// variables, in source order.
pub fn document_symbols(doc: &Document) -> Vec<DocumentSymbol> {
    let mut children: HashMap<_, Vec<_>> = HashMap::new();
    let mut roots = Vec::new();

    for (id, symbol) in doc.index.symbols() {
        let Some(decl) = &symbol.decl else { continue };
        match (symbol.kind, symbol.parent) {
            (SymbolKind::Function, _) => roots.push((decl.full_span.start, id)),
            (_, Some(parent)) => children
                .entry(parent)
                .or_default()
                .push(document_symbol(doc, symbol, decl, None)),
            (_, None) => roots.push((decl.full_span.start, id)),
        }
    }

    roots.sort_by_key(|&(start, _)| start);
    roots
        .into_iter()
        .map(|(_, id)| {
            let symbol = doc.index.symbol(id);
            let decl = symbol.decl.as_ref().unwrap();
            document_symbol(doc, symbol, decl, children.remove(&id))
        })
        .collect()
}

fn document_symbol(
    doc: &Document,
    symbol: &Symbol,
    decl: &Decl,
    children: Option<Vec<DocumentSymbol>>,
) -> DocumentSymbol {
    let (kind, detail) = match symbol.kind {
        SymbolKind::Function => {
            let params = decl
                .params
                .iter()
                .map(|param| format!("{} {}", param.ty, param.name))
                .collect::<Vec<_>>()
                .join(", ");
            (
                lsp::SymbolKind::FUNCTION,
                format!("({params}) -> {}", decl.ty),
            )
        }
        SymbolKind::Variable | SymbolKind::Parameter => {
            (lsp::SymbolKind::VARIABLE, decl.ty.to_string())
        }
    };

    #[expect(deprecated, reason = "`deprecated` has to be set even though it is")]
    DocumentSymbol {
        name: symbol.name.clone(),
        detail: Some(detail),
        kind,
        tags: None,
        deprecated: None,
        range: doc.span_to_range_utf16(&decl.full_span),
        selection_range: doc.span_to_range_utf16(&decl.name_span),
        children,
    }
}

/// Folds every block, leaving its closing line visible.
pub fn folding_ranges(doc: &Document) -> Vec<FoldingRange> {
    let mut folder = Folder {
        doc,
        ranges: Vec::new(),
    };

    for func in &doc.program.function_decls {
        folder.fold(func.span.start, func.span.end);
        folder.statements(&func.statements);
    }
    folder.statements(&doc.program.statements);

    folder.ranges
}

struct Folder<'a> {
    doc: &'a Document,
    ranges: Vec<FoldingRange>,
}

impl Folder<'_> {
    fn line(&self, offset: usize) -> u32 {
        self.doc
            .line_index
            .position(self.doc.text.inner(), offset)
            .line
    }

    fn fold(&mut self, start: usize, end: usize) {
        let start_line = self.line(start);
        let end_line = self.line(end).saturating_sub(1);
        if end_line > start_line {
            self.ranges.push(FoldingRange {
                start_line,
                end_line,
                ..FoldingRange::default()
            });
        }
    }

    fn statements(&mut self, stmts: &[Statement]) {
        for stmt in stmts {
            match stmt {
                Statement::While(whil) => {
                    self.fold(whil.span.start, whil.span.end);
                    self.statements(&whil.statements);
                }
                Statement::If(if_stmt) => {
                    let span = if_stmt.span;
                    match &if_stmt.statements_else {
                        Some(else_block) => {
                            let then_end = if_stmt
                                .statements
                                .last()
                                .map_or(if_stmt.condition.span().end, |s| s.span().end);
                            let else_start =
                                else_block.first().map_or(span.end, |s| s.span().start);
                            let sinon = self
                                .doc
                                .text
                                .inner()
                                .get(then_end..else_start)
                                .and_then(|between| between.find("sinon"));
                            if let Some(sinon) = sinon {
                                self.fold(span.start, then_end + sinon);
                                self.fold(then_end + sinon, span.end);
                            }
                            self.statements(&if_stmt.statements);
                            self.statements(else_block);
                        }
                        None => {
                            self.fold(span.start, span.end);
                            self.statements(&if_stmt.statements);
                        }
                    }
                }
                _ => {}
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_util::document;

    #[test]
    fn functions_hold_their_parameters_and_locals() {
        let doc = document(
            "entier f(entier a) {\n  entier b = a;\n  retourner b;\n}\nentier x = 1;\necrire(f(x));\n",
        );
        let symbols = document_symbols(&doc);

        let names: Vec<_> = symbols.iter().map(|s| s.name.as_str()).collect();
        assert_eq!(names, ["f", "x"]);

        let f = &symbols[0];
        assert_eq!(f.detail.as_deref(), Some("(entier a) -> entier"));
        let children: Vec<_> = f
            .children
            .iter()
            .flatten()
            .map(|s| s.name.as_str())
            .collect();
        assert_eq!(children, ["a", "b"]);
        assert_eq!(f.selection_range.start.character, 7);
    }

    #[test]
    fn folds_blocks_and_each_branch() {
        let doc = document(
            "tantque (Vrai) {\n  ecrire(1);\n}\nsi (Vrai) {\n  ecrire(1);\n} sinon {\n  ecrire(2);\n}\n",
        );
        let ranges: Vec<_> = folding_ranges(&doc)
            .iter()
            .map(|r| (r.start_line, r.end_line))
            .collect();
        assert_eq!(ranges, [(0, 1), (3, 4), (5, 6)]);
    }

    #[test]
    fn single_line_blocks_do_not_fold() {
        let doc = document("tantque (Vrai) { ecrire(1); }\n");
        assert!(folding_ranges(&doc).is_empty());
    }
}
