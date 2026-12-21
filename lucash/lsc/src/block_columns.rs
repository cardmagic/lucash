//! The columns of the head of a call with a block. The translator copies
//! the head, such as `retry 3`, into a thunk function on the same line:
//! `function __lucash_block_1_call { retry 3 __lucash_block_1; }`. An error
//! in the head gets the column that the head has in the source.

use lucash_syntax::BLOCK_PREFIX;

use crate::Diagnostic;

/// The head of a call with a block, in a line of the translated bash.
struct Head<'line> {
    /// The text of the head, the same as in the source.
    text: &'line str,
    /// The column of the first character of the head.
    column: usize,
    /// The number of characters of the head and the block word after it.
    width: usize,
}

impl Head<'_> {
    const fn holds(&self, column: usize) -> bool {
        column >= self.column && column - self.column < self.width
    }
}

/// Returns each diagnostic, with the column in the source for a
/// diagnostic in the head of a call with a block. A diagnostic whose column
/// is in the source already keeps its column.
pub fn restore(source: &str, translated: &str, diagnostics: Vec<Diagnostic>) -> Vec<Diagnostic> {
    let source_lines: Vec<&str> = source.lines().collect();
    let translated_lines: Vec<&str> = translated.lines().collect();
    diagnostics
        .into_iter()
        .map(|diagnostic| {
            if diagnostic.has_source_column() {
                return diagnostic;
            }
            let lines = (source_lines.as_slice(), translated_lines.as_slice());
            match source_position(lines, diagnostic.position()) {
                Some((line, column)) => diagnostic.moved_to(line, column),
                None => diagnostic,
            }
        })
        .collect()
}

fn source_position(
    (source_lines, translated_lines): (&[&str], &[&str]),
    position: Option<(usize, usize)>,
) -> Option<(usize, usize)> {
    let (line, column) = position?;
    let index = line.checked_sub(1)?;
    let heads = heads(translated_lines.get(index)?);
    let (order, head) = heads
        .iter()
        .enumerate()
        .find(|(_order, head)| head.holds(column))?;
    let earlier = heads
        .iter()
        .take(order)
        .filter(|other| other.text == head.text)
        .count();
    let start = source_start(source_lines.get(index)?, head.text, earlier)?;
    Some((line, start + (column - head.column)))
}

/// Returns each head of a call with a block in a translated line.
fn heads(line: &str) -> Vec<Head<'_>> {
    let marker = format!("function {BLOCK_PREFIX}");
    line.match_indices(&marker)
        .filter_map(|(index, _marker)| head_at(line, index + "function ".len()))
        .collect()
}

/// Returns the head of the thunk whose name starts at the byte `start`.
fn head_at(line: &str, start: usize) -> Option<Head<'_>> {
    let (name, rest) = line.get(start..)?.split_once("_call { ")?;
    if !name
        .chars()
        .all(|letter| letter.is_ascii_alphanumeric() || letter == '_')
    {
        return None;
    }
    let (text, _after) = rest.split_once(&format!(" {name}; }}"))?;
    let before = line.get(..line.len() - rest.len())?;
    Some(Head {
        text,
        column: before.chars().count() + 1,
        width: text.chars().count() + 1 + name.chars().count(),
    })
}

/// Returns the column of a head in a source line: the occurrence of its
/// text after `earlier` other occurrences, each followed by `do` or `{`.
fn source_start(line: &str, head: &str, earlier: usize) -> Option<usize> {
    let (index, _head) = line
        .match_indices(head)
        .filter(|(index, _head)| opens_block(line.get(index + head.len()..)))
        .nth(earlier)?;
    Some(line.get(..index)?.chars().count() + 1)
}

/// Returns `true` if the text after a head starts with space and then the
/// word that opens the block.
fn opens_block(after: Option<&str>) -> bool {
    let Some(after) = after else {
        return false;
    };
    let word = after.split_whitespace().next();
    after.starts_with(char::is_whitespace) && matches!(word, Some("do" | "{"))
}

#[cfg(test)]
mod tests {
    use crate::Diagnostic;

    const SOURCE: &str = "function it(name: string, body: block): boolean {\n  \"$body\"\n}\nit a b do\n  echo x\ndone\n";

    #[test]
    fn a_diagnostic_with_a_column_in_the_source_keeps_its_column() {
        let translated = lucash_syntax::translate(SOURCE);
        let diagnostics = vec![
            Diagnostic::at("main.lsh", 4, 34, String::from("source")).in_source(),
            Diagnostic::at("main.lsh", 4, 34, String::from("translated")),
        ];

        let restored: Vec<String> = super::restore(SOURCE, &translated, diagnostics)
            .iter()
            .map(ToString::to_string)
            .collect();

        assert_eq!(
            restored,
            [
                "main.lsh:4:34: error: source",
                "main.lsh:4:1: error: translated"
            ]
        );
    }
}
