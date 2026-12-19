//! Typed declaration commands: `local name: type = value`, and the same for
//! `declare`, `typeset`, and `readonly`. The value is bash text, so the
//! command keeps its bash meaning. Then `__lucash_type` attaches the type to
//! the variable, and the runtime checks each later assignment.

use crate::{declaration::single_quoted, signature::identifier};

/// The commands that can declare a typed name.
const KEYWORDS: [&str; 4] = ["local", "declare", "typeset", "readonly"];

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
