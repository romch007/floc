use floc_ast as ast;
use miette::NamedSource;

use crate::document::Document;

pub fn document(source: &str) -> Document {
    let (program, _) = floc_parser::parse_recover(source);
    let program = program.unwrap_or_else(|| ast::Program {
        function_decls: Vec::new(),
        statements: Vec::new(),
    });
    Document::new(NamedSource::new("test.flo", source.to_string()), program)
}

/// Strips the `|` cursor marker, returning the source and the cursor offset.
pub fn at_cursor(source: &str) -> (String, usize) {
    let offset = source
        .find('|')
        .expect("test source needs a `|` cursor marker");
    (source.replacen('|', "", 1), offset)
}
