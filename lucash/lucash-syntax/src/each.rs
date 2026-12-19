//! Blocks on a declared array: `values.each { |name| … }`.

use crate::signature::identifier;

/// A `values.each { |name|` line, with an optional body on the same line.
pub struct Each<'source> {
    indent: &'source str,
    values: &'source str,
    name: &'source str,
    rest: &'source str,
}

impl Each<'_> {
    /// Returns the name of the array that the block walks.
    pub const fn values(&self) -> &str {
        self.values
    }

    /// Returns `true` if the block also ends on this line.
    pub fn closes(&self) -> bool {
        self.rest.trim_end().ends_with('}')
    }

    /// Returns the bash line: a whole loop for a one-line block, or the
    /// opening of a loop that a later `}` closes.
    pub fn to_bash(&self) -> String {
        let opening = format!(
            "{}for {} in \"${{{}[@]}}\"; do",
            self.indent, self.name, self.values
        );
        let Some(body) = self.rest.trim_end().strip_suffix('}') else {
            return format!("{opening}{}", self.rest);
        };
        format!("{opening} {}; done", body.trim())
    }
}

/// Parses a line that opens an each block.
pub fn parse(line: &str) -> Option<Each<'_>> {
    let text = line.trim_start();
    let indent = line.strip_suffix(text)?;
    let (values, rest) = text.split_once(".each")?;
    let rest = rest.trim_start().strip_prefix('{')?.trim_start();
    let (name, rest) = rest.strip_prefix('|')?.split_once('|')?;
    Some(Each {
        indent,
        values: identifier(values)?,
        name: identifier(name.trim())?,
        rest,
    })
}
