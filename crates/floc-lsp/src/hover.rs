use tower_lsp_server::ls_types::{Hover, HoverContents, MarkupContent, MarkupKind};

use crate::document::Document;
use crate::index::{Symbol, SymbolKind};

pub fn hover(doc: &Document, offset: usize) -> Option<Hover> {
    let occurrence = doc.index.occurrence_at(offset)?;
    let symbol = doc.index.symbol(occurrence.symbol);
    let markdown = match symbol.kind {
        SymbolKind::Function => function_doc(symbol)?,
        SymbolKind::Variable | SymbolKind::Parameter => variable_doc(doc, symbol)?,
    };

    Some(Hover {
        contents: HoverContents::Markup(MarkupContent {
            kind: MarkupKind::Markdown,
            value: markdown,
        }),
        range: Some(doc.span_to_range_utf16(&occurrence.span)),
    })
}

fn variable_doc(doc: &Document, symbol: &Symbol) -> Option<String> {
    let decl = symbol.decl.as_ref()?;
    let role = match (symbol.kind, symbol.parent) {
        (SymbolKind::Parameter, Some(parent)) => {
            format!("parameter of `{}`", doc.index.symbol(parent).name)
        }
        (_, Some(parent)) => format!("local variable of `{}`", doc.index.symbol(parent).name),
        _ => "variable".to_string(),
    };

    Some(format!(
        "```flo\n{} {}\n```\n\n---\n\n{role}",
        decl.ty, symbol.name
    ))
}

fn function_doc(function: &Symbol) -> Option<String> {
    let decl = function.decl.as_ref()?;
    let mut markdown = format!("function **{}**\n\n---\n\n", function.name);

    markdown += &format!("-> **{}**\n", decl.ty);
    markdown += "\n\n---\n\nparameters:\n";
    for param in &decl.params {
        markdown += &format!(" - **{} {}**\n", param.ty, param.name);
    }

    Some(markdown)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_util::{at_cursor, document};

    fn hover_text(source: &str) -> Option<String> {
        let (source, offset) = at_cursor(source);
        let hover = hover(&document(&source), offset)?;
        match hover.contents {
            HoverContents::Markup(markup) => Some(markup.value),
            _ => None,
        }
    }

    #[test]
    fn variable_shows_type_and_role() {
        let text = hover_text("entier x = 1;\necrire(|x);\n").unwrap();
        assert!(text.contains("entier x"));
        assert!(text.ends_with("variable"));
    }

    #[test]
    fn parameter_and_local_name_their_function() {
        let source = "entier f(booleen a) { entier b = 1; retourner b; }\necrire(f(Vrai));\n";
        let param = hover_text(&source.replace("(booleen a", "(booleen |a")).unwrap();
        assert!(param.contains("booleen a"));
        assert!(param.ends_with("parameter of `f`"));

        let local = hover_text(&source.replace("retourner b", "retourner |b")).unwrap();
        assert!(local.ends_with("local variable of `f`"));
    }

    #[test]
    fn function_shows_signature() {
        let text = hover_text("entier f(entier a) { retourner a; }\n|f(1);\n").unwrap();
        assert!(text.contains("function **f**"));
        assert!(text.contains("**entier a**"));
    }

    #[test]
    fn undeclared_name_has_no_hover() {
        assert!(hover_text("ecrire(|y);\n").is_none());
    }
}
