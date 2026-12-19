//! Loops over a declared value: `for (const name of values) {`.

use crate::signature::identifier;

/// A `for (const name of values) {` line.
pub struct ForOf<'source> {
    indent: &'source str,
    name: &'source str,
    values: &'source str,
}

impl ForOf<'_> {
    /// Returns the bash line that opens the loop.
    pub fn to_bash(&self) -> String {
        format!(
            "{}for {} in \"${{{}[@]}}\"; do",
            self.indent, self.name, self.values
        )
    }
}

/// Parses a line that opens a for-of loop over a name.
pub fn parse(line: &str) -> Option<ForOf<'_>> {
    let text = line.trim_start();
    let indent = line.strip_suffix(text)?;
    let (name, rest) = text.strip_prefix("for (const ")?.split_once(" of ")?;
    let (values, rest) = rest.rsplit_once(')')?;
    if rest.trim() != "{" {
        return None;
    }
    Some(ForOf {
        indent,
        name: identifier(name.trim())?,
        values: identifier(values.trim())?,
    })
}
