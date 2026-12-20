use tower_lsp_server::ls_types::{Range, TextEdit};

use crate::document::Document;
use crate::index::RefKind;

pub fn definition(doc: &Document, offset: usize) -> Option<Range> {
    let decl = doc.index.symbol_at(offset)?.decl.as_ref()?;
    Some(doc.span_to_range_utf16(&decl.name_span))
}

pub fn references(doc: &Document, offset: usize, include_declaration: bool) -> Vec<Range> {
    let Some(occurrence) = doc.index.occurrence_at(offset) else {
        return Vec::new();
    };

    doc.index
        .occurrences_of(occurrence.symbol)
        .filter(|o| include_declaration || o.kind != RefKind::Decl)
        .map(|o| doc.span_to_range_utf16(&o.span))
        .collect()
}

/// Range of the declared name under the cursor; undeclared names can't be
/// renamed since there is no declaration to anchor the new name.
pub fn prepare_rename(doc: &Document, offset: usize) -> Option<Range> {
    let occurrence = doc.index.occurrence_at(offset)?;
    doc.index.symbol(occurrence.symbol).decl.as_ref()?;
    Some(doc.span_to_range_utf16(&occurrence.span))
}

pub fn rename(doc: &Document, offset: usize, new_name: &str) -> Result<Vec<TextEdit>, String> {
    let occurrence = doc
        .index
        .occurrence_at(offset)
        .filter(|o| doc.index.symbol(o.symbol).decl.is_some())
        .ok_or("no declared symbol under the cursor")?;

    if !floc_lexer::is_identifier(new_name) {
        return Err(format!("`{new_name}` is not a valid identifier"));
    }
    if !doc
        .index
        .can_rename(&doc.program, occurrence.symbol, new_name)
    {
        return Err(format!("`{new_name}` conflicts with an existing name"));
    }

    Ok(doc
        .index
        .occurrences_of(occurrence.symbol)
        .map(|o| TextEdit {
            range: doc.span_to_range_utf16(&o.span),
            new_text: new_name.to_string(),
        })
        .collect())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_util::{at_cursor, document};
    use tower_lsp_server::ls_types::Position;

    fn pos(line: u32, character: u32) -> Position {
        Position { line, character }
    }

    #[test]
    fn definition_jumps_to_the_declared_name() {
        let (source, offset) = at_cursor("entier x = 1;\necrire(|x);\n");
        let range = definition(&document(&source), offset).unwrap();
        assert_eq!((range.start, range.end), (pos(0, 7), pos(0, 8)));
    }

    #[test]
    fn definition_of_a_call_is_the_function_name() {
        let (source, offset) = at_cursor("entier f() { retourner 1; }\necrire(|f());\n");
        let range = definition(&document(&source), offset).unwrap();
        assert_eq!(range.start, pos(0, 7));
    }

    #[test]
    fn undeclared_name_has_no_definition() {
        let (source, offset) = at_cursor("ecrire(|y);\n");
        assert!(definition(&document(&source), offset).is_none());
    }

    #[test]
    fn references_can_leave_out_the_declaration() {
        let (source, offset) = at_cursor("entier x = 1;\nx = x + 1;\necrire(|x);\n");
        let doc = document(&source);
        assert_eq!(references(&doc, offset, true).len(), 4);

        let without = references(&doc, offset, false);
        assert_eq!(without.len(), 3);
        assert!(without.iter().all(|range| range.start.line > 0));
    }

    #[test]
    fn rename_edits_every_occurrence() {
        let (source, offset) = at_cursor("entier |x = 1;\nx = x + 1;\necrire(x);\n");
        let edits = rename(&document(&source), offset, "total").unwrap();
        assert_eq!(edits.len(), 4);
        assert!(edits.iter().all(|edit| edit.new_text == "total"));
    }

    #[test]
    fn rename_rejects_keywords_and_conflicts() {
        let (source, offset) = at_cursor("entier |x = 1;\nentier y = 2;\necrire(x + y);\n");
        let doc = document(&source);
        assert!(rename(&doc, offset, "tantque").is_err());
        assert!(rename(&doc, offset, "y").is_err());
    }

    #[test]
    fn undeclared_name_cannot_be_renamed() {
        let (source, offset) = at_cursor("ecrire(|y);\n");
        let doc = document(&source);
        assert!(prepare_rename(&doc, offset).is_none());
        assert!(rename(&doc, offset, "z").is_err());
    }
}
