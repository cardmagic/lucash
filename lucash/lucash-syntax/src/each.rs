//! Blocks on a declared array: `values.each { |name| … }` and
//! `values.each do |name| … done`.

use crate::signature::identifier;

/// The word that opens a block.
enum Opener {
    /// `{`: the translator changes the closing `}` to `done`.
    Brace,
    /// `do`: the block ends at a bash `done`, which stays as it is.
    Do,
}

/// A `values.each { |name|` or `values.each do |name|` line, with an
/// optional body on the same line.
pub struct Each<'source> {
    indent: &'source str,
    values: &'source str,
    name: &'source str,
    opener: Opener,
    rest: &'source str,
}

impl Each<'_> {
    /// Returns the name of the array that the block walks.
    pub const fn values(&self) -> &str {
        self.values
    }

    /// Returns `true` if a later line with only `}` closes the block.
    pub fn waits_for_brace(&self) -> bool {
        match self.opener {
            Opener::Brace => !self.rest.trim_end().ends_with('}'),
            Opener::Do => false,
        }
    }

    /// Returns the bash line: a whole loop for a one-line block, or the
    /// opening of a loop that a later line closes.
    pub fn to_bash(&self) -> String {
        let opening = format!(
            "{}for {} in \"${{{}[@]}}\"; do",
            self.indent, self.name, self.values
        );
        if matches!(self.opener, Opener::Do) {
            return if self.rest.is_empty() {
                opening
            } else {
                format!("{opening} {}", self.rest)
            };
        }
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
    let rest = rest.trim_start();
    let (opener, rest) = match rest.strip_prefix('{') {
        Some(rest) => (Opener::Brace, rest),
        None => (Opener::Do, rest.strip_prefix("do")?),
    };
    let (name, rest) = rest.trim_start().strip_prefix('|')?.split_once('|')?;
    Some(Each {
        indent,
        values: identifier(values)?,
        name: identifier(name.trim())?,
        opener,
        rest: rest.trim_start(),
    })
}
