//! Declarations: `const name: type = expression` and `var name: type = expression`.

use crate::signature::identifier;

/// A `const` or `var` declaration on one line.
pub struct Declaration<'source> {
    indent: &'source str,
    keyword: &'source str,
    name: &'source str,
    type_text: &'source str,
    expression: &'source str,
}

impl Declaration<'_> {
    /// Returns the declared name.
    pub const fn name(&self) -> &str {
        self.name
    }

    /// Returns the text of the declared type, or empty text without one.
    pub const fn type_text(&self) -> &str {
        self.type_text
    }

    /// Returns the bash line that calls the declare builtin.
    pub fn to_bash(&self) -> String {
        format!(
            "{}__lucash_declare {} {} {} {} \"${{BASH_SOURCE[0]:-$0}}\" \"$LINENO\"",
            self.indent,
            self.keyword,
            self.name,
            single_quoted(self.type_text),
            single_quoted(self.expression)
        )
    }
}

/// Parses a line that holds a declaration. Returns `None` for any other line,
/// including a command named `const` or `var` without an assignment.
pub fn parse(line: &str) -> Option<Declaration<'_>> {
    let text = line.trim_start();
    let indent = line.strip_suffix(text)?;
    let (keyword, rest) = text.split_once(' ')?;
    if keyword != "const" && keyword != "var" {
        return None;
    }
    let (target, expression) = rest.split_once('=')?;
    let (name, type_text) = target
        .split_once(':')
        .map_or((target, ""), |(name, type_text)| (name, type_text.trim()));
    Some(Declaration {
        indent,
        keyword,
        name: identifier(name.trim())?,
        type_text,
        expression: expression.trim(),
    })
}

/// Returns the text in bash single quotes.
pub fn single_quoted(text: &str) -> String {
    format!("'{}'", text.replace('\'', "'\\''"))
}
