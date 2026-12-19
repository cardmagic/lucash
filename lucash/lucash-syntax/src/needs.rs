//! `needs` lines: `needs COMMAND` and `needs COMMAND "RANGE"`.
//!
//! A `needs` line starts at the first column. Lucash checks each `needs`
//! line of a file before the first line of the file runs.

use std::fmt::Write as _;

use crate::declaration::single_quoted;

const FILE: &str = "\"${BASH_SOURCE[0]:-$0}\"";

/// One `needs` line.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Need<'line> {
    /// The name of the command.
    pub name: &'line str,
    /// The range of the version, if the line has one.
    pub range: Option<&'line str>,
    /// The column of the `"` before the range, or 0 without a range.
    pub range_column: usize,
}

/// Returns the `needs` line on a line of text: `needs`, a command name,
/// and an optional range in double quotes. Each other line, such as an
/// indented line or a range without quotes, stays bash.
pub fn parse(line: &str) -> Option<Need<'_>> {
    let line = line.trim_end();
    let rest = line.strip_prefix("needs ")?;
    let name_text = rest.trim_start();
    let (name, after) = name_text
        .split_once(' ')
        .map_or((name_text, ""), |(name, after)| (name, after.trim_start()));
    if !is_command_name(name) {
        return None;
    }
    if after.is_empty() {
        return Some(Need {
            name,
            range: None,
            range_column: 0,
        });
    }
    let range = after.strip_prefix('"')?.strip_suffix('"')?;
    if range.contains(['"', '\\', '$', '`']) {
        return None;
    }
    Some(Need {
        name,
        range: Some(range),
        range_column: line.len() - after.len() + 1,
    })
}

/// Returns `true` for a command name: letters, digits, `.`, `_`, `+`, and
/// `-`, but not `-` first.
fn is_command_name(name: &str) -> bool {
    let allowed = |character: char| character.is_ascii_alphanumeric() || "._+-".contains(character);
    !name.is_empty() && !name.starts_with('-') && name.chars().all(allowed)
}

/// Returns the bash line for a `needs` line: a call without words, which
/// keeps the status of the last command, because the checks run before
/// the first line.
pub fn line(text: &str) -> Option<String> {
    parse(text).map(|_need| String::from("__lucash_needs"))
}

/// Returns the bash text that checks each `needs` line of a program, to
/// put in front of its first line, or empty text without `needs` lines.
pub fn checks(source: &str) -> String {
    let words = source
        .lines()
        .zip(1..)
        .filter_map(|(text, number): (&str, usize)| Some((parse(text)?, number)))
        .fold(String::new(), |mut words, (need, number)| {
            let range = single_quoted(need.range.unwrap_or_default());
            let _ = write!(words, " {number} {} {range}", need.name);
            words
        });
    if words.is_empty() {
        return words;
    }
    format!("__lucash_needs {FILE}{words}; ")
}
