//! Type alias lines: `type Name = type`. The line is lucash only with `=`
//! as its third word, so `type ls` stays the bash builtin.

use crate::{declaration::single_quoted, signature::identifier};

/// A `type Name = …` line.
pub struct TypeAlias<'source> {
    indent: &'source str,
    name: &'source str,
    type_text: &'source str,
}

impl TypeAlias<'_> {
    /// Returns the name of the alias.
    pub const fn name(&self) -> &str {
        self.name
    }

    /// Returns the bash line that calls the alias builtin.
    pub fn to_bash(&self) -> String {
        format!(
            "{}__lucash_type_alias {} {} \"${{BASH_SOURCE[0]:-$0}}\" \"$LINENO\"",
            self.indent,
            self.name,
            single_quoted(self.type_text)
        )
    }
}

/// Parses a type alias line. Returns `None` for each other line, such as a
/// call of the `type` builtin.
pub fn parse(line: &str) -> Option<TypeAlias<'_>> {
    let text = line.trim_start();
    let indent = line.strip_suffix(text)?;
    let rest = text.strip_prefix("type ")?.trim_start();
    let (name, rest) = rest.split_once(char::is_whitespace)?;
    let type_text = rest.trim_start().strip_prefix("= ")?.trim();
    if type_text.is_empty() {
        return None;
    }
    Some(TypeAlias {
        indent,
        name: identifier(name)?,
        type_text,
    })
}
