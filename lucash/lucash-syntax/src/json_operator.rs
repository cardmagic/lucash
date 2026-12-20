//! The `${name@J}` operator: the JSON text of a value. Bash rejects the `J`
//! transform as a bad substitution, so the form is free. The translator
//! writes `$(__lucash_json name)` in its place. In single quotes, or after a
//! backslash, the form stays text.

use std::borrow::Cow;

use crate::signature::identifier;

/// Returns the line with each `${name@J}` outside single quotes replaced by
/// a call of the `__lucash_json` builtin.
pub fn rewrite(line: &str) -> Cow<'_, str> {
    if !line.contains("@J}") {
        return Cow::Borrowed(line);
    }
    let mut scanner = Scanner::default();
    let mut result = String::with_capacity(line.len());
    let mut position = 0;
    while let Some(rest) = line.get(position..) {
        let Some(character) = rest.chars().next() else {
            break;
        };
        if let Some((name, length)) = scanner.operator(rest) {
            result.push_str("$(__lucash_json ");
            result.push_str(name);
            result.push(')');
            position += length;
            continue;
        }
        scanner.step(character);
        result.push(character);
        position += character.len_utf8();
    }
    Cow::Owned(result)
}

/// The quote state at a place in a line.
#[derive(Default)]
struct Scanner {
    single: bool,
    double: bool,
    escaped: bool,
}

impl Scanner {
    /// Returns the name in a `${name@J}` at the start of `text`, and the
    /// length of the form, if the form is not in single quotes and has no
    /// backslash before it.
    fn operator<'text>(&self, text: &'text str) -> Option<(&'text str, usize)> {
        if self.single || self.escaped {
            return None;
        }
        let inner = text.strip_prefix("${")?;
        let (name, _after) = inner.split_once("@J}")?;
        let name = identifier(name)?;
        Some((name, name.len() + "${@J}".len()))
    }

    const fn step(&mut self, character: char) {
        if self.escaped {
            self.escaped = false;
            return;
        }
        match character {
            '\\' if !self.single => self.escaped = true,
            '\'' if !self.double => self.single = !self.single,
            '"' if !self.single => self.double = !self.double,
            _ => {}
        }
    }
}
