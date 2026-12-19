//! Blocks on a declared name: `values.each { |name| … }` and
//! `values.each do |name| … done`. The receiver can also be a chain or an
//! index that starts with the declared name, such as
//! `hosts.filter(h => h.startsWith("web")).each { |h| … }` or
//! `groups[0].each { |h| … }`.

use crate::{declaration::single_quoted, signature::identifier, tokens};

/// The temporary variable that holds the value of a chain for its loop.
/// Bash expands the word list of a `for` loop once, so a nested loop can
/// use the same name.
const VALUES: &str = "__lucash_values";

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
    receiver: &'source str,
    values: &'source str,
    name: &'source str,
    opener: Opener,
    rest: &'source str,
}

impl Each<'_> {
    /// Returns the declared name at the start of the receiver.
    pub const fn values(&self) -> &str {
        self.values
    }

    /// Returns `true` if a later line with only `}` closes the block.
    pub fn waits_for_brace(&self) -> bool {
        match self.opener {
            Opener::Brace => !tokens::ends_with_brace(self.rest),
            Opener::Do => false,
        }
    }

    /// Returns the bash line that opens the loop. A chain or an index gets
    /// its value first, in a temporary variable.
    pub fn loop_opening(&self) -> String {
        let (indent, name) = (self.indent, self.name);
        if self.receiver == self.values {
            return format!("{indent}for {name} in \"${{{}[@]}}\"; do", self.values);
        }
        format!(
            "{indent}__lucash_declare var {VALUES} '' {} \"${{BASH_SOURCE[0]:-$0}}\" \"$LINENO\" \
             && for {name} in \"${{{VALUES}[@]}}\"; do",
            single_quoted(self.receiver)
        )
    }

    /// Returns the text after `|name|` on the line.
    pub const fn rest(&self) -> &str {
        self.rest
    }

    /// Returns the bash line for a block that needs no later `}`: a block
    /// on one line, or a `do` block, which a bash `done` ends.
    pub fn to_bash(&self) -> String {
        let opening = self.loop_opening();
        let body = match self.opener {
            Opener::Brace => self
                .rest
                .trim_end()
                .strip_suffix('}')
                .map(|body| closed_body(body.trim())),
            Opener::Do => Some(self.rest.to_owned()),
        };
        match body.filter(|body| !body.is_empty()) {
            Some(body) => format!("{opening} {body}"),
            None => opening,
        }
    }
}

/// Parses a line that opens an each block. The receiver is the text before
/// the first `.each` that a block opener follows and that gives a valid
/// expression, else before the first `.each` that a block opener follows.
pub fn parse(line: &str) -> Option<Each<'_>> {
    let text = line.trim_start();
    let indent = line.strip_suffix(text)?;
    let candidates: Vec<(&str, Opener, &str, &str)> = text
        .match_indices(".each")
        .filter_map(|(index, each)| {
            let (opener, name, rest) = opener(text.get(index + each.len()..)?)?;
            Some((text.get(..index)?, opener, name, rest))
        })
        .collect();
    let index = candidates
        .iter()
        .position(|(receiver, ..)| crate::expression::parse(receiver).is_ok())
        .unwrap_or(0);
    let (receiver, opener, name, rest) = candidates.into_iter().nth(index)?;
    Some(Each {
        indent,
        receiver,
        values: declared_name(receiver)?,
        name,
        opener,
        rest,
    })
}

/// Parses the text after `.each`: ` { |name| rest` or ` do |name| rest`.
fn opener(text: &str) -> Option<(Opener, &str, &str)> {
    let text = text.trim_start();
    let (opener, rest) = match text.strip_prefix('{') {
        Some(rest) => (Opener::Brace, rest),
        None => (Opener::Do, text.strip_prefix("do")?),
    };
    let (name, rest) = rest.trim_start().strip_prefix('|')?.split_once('|')?;
    Some((opener, identifier(name.trim())?, rest.trim_start()))
}

/// Returns the name at the start of a receiver: the whole receiver, or a
/// name before `.` or `[`.
fn declared_name(receiver: &str) -> Option<&str> {
    let end = receiver.find(['.', '[']).unwrap_or(receiver.len());
    identifier(receiver.get(..end)?)
}

/// Returns the body of a one-line block with the `done` that ends the loop.
fn closed_body(body: &str) -> String {
    format!("{} done", tokens::terminated(body))
}
