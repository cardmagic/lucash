//! A scan of text with brackets and quotes: the parameter list of a
//! signature holds types such as `Record<string, number>` and
//! `{ host: string }`, so a plain split at `,` or `)` is wrong.

/// Returns the byte index of each character of the text that is outside
/// quotes and outside brackets, with the character.
fn top_level(text: &str) -> impl Iterator<Item = (usize, char)> + '_ {
    let mut depth = 0_usize;
    let mut quote: Option<char> = None;
    let mut escaped = false;
    text.char_indices().filter(move |&(_index, character)| {
        if let Some(open) = quote {
            let closes = character == open && !escaped;
            escaped = character == '\\' && !escaped && open == '"';
            if closes {
                quote = None;
            }
            return false;
        }
        match character {
            '"' | '\'' => quote = Some(character),
            '(' | '[' | '{' | '<' => depth += 1,
            ')' | ']' | '}' | '>' if depth > 0 => depth -= 1,
            _other => return depth == 0,
        }
        false
    })
}

/// Returns the byte index of the `)` that closes a list, in the text after
/// its `(`.
pub fn closing(text: &str) -> Option<usize> {
    top_level(text)
        .find(|&(_index, character)| character == ')')
        .map(|(index, _character)| index)
}

/// Splits the text at each separator outside quotes and brackets.
pub fn split(text: &str, separator: char) -> Vec<&str> {
    let mut parts = Vec::new();
    let mut start = 0;
    for (index, _character) in top_level(text).filter(|&(_index, found)| found == separator) {
        parts.push(text.get(start..index).unwrap_or_default());
        start = index + separator.len_utf8();
    }
    parts.push(text.get(start..).unwrap_or_default());
    parts
}
