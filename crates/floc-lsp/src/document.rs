use std::sync::Arc;

use floc_analyzer::Analyzer;
use floc_ast as ast;
use floc_span::Span;
use miette::NamedSource;
use tower_lsp_server::ls_types::{Diagnostic, DiagnosticSeverity, Position, Range};

use crate::index::SymbolIndex;
use crate::line_index::LineIndex;

#[derive(Debug)]
pub struct Document {
    pub text: NamedSource<String>,
    pub line_index: LineIndex,
    pub program: ast::Program,
    pub index: SymbolIndex,
}

impl Document {
    pub fn new(text: NamedSource<String>, program: ast::Program) -> Self {
        Self {
            line_index: LineIndex::new(text.inner()),
            index: SymbolIndex::build(&program),
            text,
            program,
        }
    }

    pub fn pos_to_offset(&self, position: Position) -> usize {
        self.line_index.offset(self.text.inner(), position)
    }

    pub fn span_to_range_utf16(&self, span: &Span) -> Range {
        let text = self.text.inner();
        Range {
            start: self.line_index.position(text, span.start),
            end: self.line_index.position(text, span.end),
        }
    }
}

/// Parse and analyze `text`, producing the document and the diagnostics to
/// publish. Parse errors are reported on their own; semantic analysis only runs
/// once the source parses cleanly, to avoid cascading noise from poison nodes.
pub fn analyze_source(text: String) -> (Arc<Document>, Vec<Diagnostic>) {
    let source = NamedSource::new("lsp.flo", text);
    let (program, parse_diagnostics) = floc_parser::parse_recover(source.inner().as_str());

    let program = program.unwrap_or_else(|| ast::Program {
        function_decls: Vec::new(),
        statements: Vec::new(),
    });
    let document = Arc::new(Document::new(source.clone(), program));

    let diagnostics = if parse_diagnostics.is_empty() {
        // The non-`Send` analyzer stays in this sync function, away from awaits.
        let mut analyzer = Analyzer::new(Arc::new(source));
        analyzer.analyze_program(&document.program);
        collect_diagnostics(&analyzer, &document)
    } else {
        parse_diagnostics
            .into_iter()
            .map(|diagnostic| Diagnostic {
                range: document.span_to_range_utf16(&diagnostic.span),
                message: diagnostic.message,
                severity: Some(DiagnosticSeverity::ERROR),
                ..Default::default()
            })
            .collect()
    };

    (document, diagnostics)
}

fn collect_diagnostics(analyzer: &Analyzer, document: &Document) -> Vec<Diagnostic> {
    let mut diagnostics = Vec::new();

    for error in analyzer.errors() {
        let range = error
            .main_span()
            .map(|s| document.span_to_range_utf16(s))
            .unwrap_or_default();

        diagnostics.push(Diagnostic {
            range,
            message: error.to_string(),
            severity: Some(DiagnosticSeverity::ERROR),
            ..Default::default()
        });
    }

    for warning in analyzer.warnings() {
        let range = warning
            .main_span()
            .map(|s| document.span_to_range_utf16(s))
            .unwrap_or_default();

        diagnostics.push(Diagnostic {
            range,
            message: warning.to_string(),
            severity: Some(DiagnosticSeverity::WARNING),
            ..Default::default()
        });
    }

    diagnostics
}

#[cfg(test)]
mod tests {
    use super::*;

    fn document(text: &str) -> Document {
        Document::new(
            NamedSource::new("test.flo", text.to_string()),
            ast::Program {
                function_decls: Vec::new(),
                statements: Vec::new(),
            },
        )
    }

    #[test]
    fn pos_to_offset_handles_crlf() {
        let text = "entier a = 1;\r\nentier b = 2;\r\necrire(b);";
        let doc = document(text);

        let offset = doc.pos_to_offset(Position {
            line: 2,
            character: 7,
        });
        assert_eq!(offset, text.find("b);").unwrap());
    }

    #[test]
    fn pos_to_offset_counts_utf16_units() {
        // `é` is 2 bytes in UTF-8 but 1 UTF-16 unit; `😀` is 4 bytes and 2 units.
        let text = "# é😀\necrire(x);";
        let doc = document(text);

        assert_eq!(
            doc.pos_to_offset(Position {
                line: 0,
                character: 3
            }),
            4
        );
        assert_eq!(
            doc.pos_to_offset(Position {
                line: 0,
                character: 5
            }),
            8
        );
        assert_eq!(
            doc.pos_to_offset(Position {
                line: 1,
                character: 7
            }),
            text.find("x);").unwrap()
        );
    }

    #[test]
    fn pos_to_offset_clamps_to_line_end() {
        let doc = document("ab\r\ncd");
        assert_eq!(
            doc.pos_to_offset(Position {
                line: 0,
                character: 10
            }),
            2
        );
        assert_eq!(
            doc.pos_to_offset(Position {
                line: 5,
                character: 0
            }),
            6
        );
    }
}
