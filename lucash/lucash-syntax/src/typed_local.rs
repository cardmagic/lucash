//! Typed declaration commands: `local name: type = value`, and the same for
//! `declare`, `typeset`, and `readonly`. The value is bash text, so the
//! command keeps its bash meaning. Then `__lucash_type` attaches the type to
//! the variable, and the runtime checks each later assignment.
//!
//! A typed declaration command can be at the start of a line, or after a
//! separator such as `;`, or after `{`, `then`, or `do`. The tokenizer of
//! the bash engine finds these places, so a keyword in quotes or as an
//! argument does not count. The command ends at the next operator that
//! ends a command, such as `;` or `&&`. A type can hold `<`, `>`, `|`, and
//! parentheses, so these operators do not end it.

use brush_parser::Token;

use crate::{declaration::single_quoted, signature::identifier, tokens};

/// The commands that can declare a typed name.
const KEYWORDS: [&str; 4] = ["local", "declare", "typeset", "readonly"];

/// The operators that end a typed declaration command.
const ENDS: [&str; 8] = [";", "&&", "||", "&", ";;", ";&", ";;&", "\n"];

/// A typed declaration command on one line.
pub struct TypedLocal<'source> {
    indent: &'source str,
    keyword: &'source str,
    name: &'source str,
    type_text: &'source str,
    value: Option<&'source str>,
}

impl TypedLocal<'_> {
    /// Returns the bash line: the command without the type, then the call
    /// that attaches the type.
    pub fn to_bash(&self) -> String {
        let command = self.value.map_or_else(
            || format!("{} {}", self.keyword, self.name),
            |value| format!("{} {}={value}", self.keyword, self.name),
        );
        format!(
            "{}{command}; __lucash_type {} {} {} \"${{BASH_SOURCE[0]:-$0}}\" \"$LINENO\"",
            self.indent,
            self.keyword,
            self.name,
            single_quoted(self.type_text)
        )
    }
}

/// Parses a typed declaration command. Returns `None` for a bash form, such
/// as `local count=0` or `declare -A ports`.
pub fn parse(line: &str) -> Option<TypedLocal<'_>> {
    let text = line.trim_start();
    let indent = line.strip_suffix(text)?;
    let (keyword, rest) = text.split_once(' ')?;
    if !KEYWORDS.contains(&keyword) {
        return None;
    }
    let (name, annotation) = rest.split_once(':')?;
    let (type_text, value) = annotation
        .split_once('=')
        .map_or((annotation, None), |(type_text, value)| {
            (type_text, Some(value.trim()))
        });
    let type_text = type_text.trim();
    if type_text.is_empty() {
        return None;
    }
    Some(TypedLocal {
        indent,
        keyword,
        name: identifier(name.trim())?,
        type_text,
        value,
    })
}

/// A change to a line: the bytes from `start` to `end` become `text`.
pub struct Edit {
    /// The byte offset of the first byte to replace.
    pub start: usize,
    /// The byte offset after the last byte to replace.
    pub end: usize,
    /// The new text.
    pub text: String,
}

/// Returns an edit for each typed declaration command in a line of bash.
pub fn edits(line: &str) -> Vec<Edit> {
    if !line.contains(':') {
        return Vec::new();
    }
    let Some(tokens) = tokens::of(line) else {
        return Vec::new();
    };
    (0..tokens.len())
        .filter_map(|index| edit_at(line, &tokens, index))
        .collect()
}

/// Returns the edit for a typed declaration command that starts at the
/// token at `index`.
fn edit_at(line: &str, tokens: &[Token], index: usize) -> Option<Edit> {
    let Some(Token::Word(word, location)) = tokens.get(index) else {
        return None;
    };
    let keyword = KEYWORDS.contains(&word.as_str());
    if !keyword || !tokens::starts_command(tokens::before(tokens, index, 1)) {
        return None;
    }
    let start = location.start.byte_offset;
    let last = tokens
        .get(index..)?
        .iter()
        .take_while(|token| !matches!(token, Token::Operator(operator, _) if ENDS.contains(&operator.as_str())))
        .last()?;
    let end = match last {
        Token::Word(_, span) | Token::Operator(_, span) => span.end.byte_offset,
    };
    let text = parse(line.get(start..end)?)?.to_bash();
    Some(Edit { start, end, text })
}

/// Returns the text with each edit. The edits are in order and do not
/// overlap.
pub fn apply(text: &str, edits: &[Edit]) -> String {
    let mut result = String::with_capacity(text.len());
    let mut position = 0;
    for edit in edits {
        result.push_str(text.get(position..edit.start).unwrap_or_default());
        result.push_str(&edit.text);
        position = edit.end;
    }
    result.push_str(text.get(position..).unwrap_or_default());
    result
}
