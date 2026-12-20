use tower_lsp_server::ls_types::Position;

/// Converts between byte offsets and LSP positions, which count UTF-16 code
/// units within a line.
#[derive(Debug)]
pub struct LineIndex {
    line_starts: Vec<usize>,
}

impl LineIndex {
    #[must_use]
    pub fn new(text: &str) -> Self {
        let line_starts = std::iter::once(0)
            .chain(text.match_indices('\n').map(|(i, _)| i + 1))
            .collect();
        Self { line_starts }
    }

    /// Positions past the end of a line clamp to before its line break.
    #[must_use]
    pub fn offset(&self, text: &str, position: Position) -> usize {
        let line = position.line as usize;
        let Some(&start) = self.line_starts.get(line) else {
            return text.len();
        };
        let end = self
            .line_starts
            .get(line + 1)
            .copied()
            .unwrap_or(text.len());

        let mut character = 0;
        for (i, ch) in text[start..end].char_indices() {
            if character >= position.character || ch == '\r' || ch == '\n' {
                return start + i;
            }
            character += ch.len_utf16() as u32;
        }
        end
    }

    #[must_use]
    pub fn position(&self, text: &str, offset: usize) -> Position {
        let mut offset = offset.min(text.len());
        while !text.is_char_boundary(offset) {
            offset -= 1;
        }

        let line = self.line_starts.partition_point(|&start| start <= offset) - 1;
        let start = self.line_starts[line];
        let character = text[start..offset]
            .chars()
            .map(char::len_utf16)
            .sum::<usize>();

        Position {
            line: line as u32,
            character: character as u32,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn position_round_trips_through_offset() {
        let text = "# é😀\r\necrire(x);\n\nz";
        let index = LineIndex::new(text);

        // The `\n` of a CRLF has no position of its own: it clamps to the `\r`.
        let offsets = text.char_indices().filter(|&(_, ch)| ch != '\n');
        for (offset, _) in offsets.chain([(text.len(), ' ')]) {
            let position = index.position(text, offset);
            assert_eq!(index.offset(text, position), offset, "offset {offset}");
        }
    }

    #[test]
    fn position_counts_utf16_units() {
        let text = "é😀x\ny";
        let index = LineIndex::new(text);

        assert_eq!(
            index.position(text, text.find('x').unwrap()),
            Position {
                line: 0,
                character: 3
            }
        );
        assert_eq!(
            index.position(text, text.len()),
            Position {
                line: 1,
                character: 1
            }
        );
    }
}
