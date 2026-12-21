//! Request only source bindings, excluding auxiliary solver variables.

use crate::verify_encode::{Names, Sort};
use std::fmt::Write as _;

pub fn requests(names: &Names, input: &mut String) -> String {
    let mut commands = String::new();
    for (index, term) in names.values().enumerate() {
        let _ = writeln!(
            input,
            "(define-fun m{index} () {} {})",
            term.sort.name(),
            term.text
        );
        let _ = writeln!(commands, "(get-value (m{index}))");
    }
    commands
}

pub fn bindings(names: &Names, output: &str) -> Option<String> {
    let mut remaining = output.trim();
    let mut values = Vec::new();
    for (index, (name, term)) in names.iter().enumerate() {
        let start = remaining.strip_prefix(&format!("((m{index}"))?;
        if !start.starts_with(char::is_whitespace) {
            return None;
        }
        let (raw, rest) = value(start.trim_start())?;
        remaining = rest.trim_start().strip_prefix("))")?.trim_start();
        let display = match term.sort {
            Sort::Null if raw == "false" => String::from("null"),
            Sort::Bool if matches!(raw, "true" | "false") => raw.to_owned(),
            Sort::Text if raw.starts_with('"') => raw.to_owned(),
            Sort::Real if raw.starts_with(|ch: char| ch.is_ascii_digit() || ch == '(') => real(raw),
            Sort::Real | Sort::Bool | Sort::Null | Sort::Text => return None,
        };
        values.push(format!("{name}={display}"));
    }
    remaining.is_empty().then(|| values.join(", "))
}

fn real(raw: &str) -> String {
    let normalized = raw.split_whitespace().collect::<Vec<_>>().join(" ");
    let unsigned = normalized
        .strip_prefix("(- ")
        .and_then(|term| term.strip_suffix(')'));
    let magnitude = unsigned.unwrap_or(&normalized);
    let number = magnitude.strip_suffix(".0").unwrap_or(magnitude);
    if unsigned.is_some() {
        format!("-{number}")
    } else {
        number.to_owned()
    }
}

fn quoted(text: &str) -> Option<(&str, &str)> {
    let mut characters = text.char_indices().skip(1).peekable();
    while let Some((end, next)) = characters.next() {
        if next == '"' && characters.next_if(|(_, ch)| *ch == '"').is_none() {
            return text.split_at_checked(end + 1);
        }
    }
    None
}

fn value(text: &str) -> Option<(&str, &str)> {
    let mut depth = 0_usize;
    for (index, character) in text.char_indices() {
        match character {
            '"' => return quoted(text),
            '(' => depth += 1,
            ')' if depth == 0 => return text.split_at_checked(index),
            ')' => depth -= 1,
            _ => {}
        }
    }
    None
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::verify_encode::Term;

    #[test]
    fn preserves_quotes_parentheses_and_rationals() {
        let names = Names::from([
            ("number".into(), Term::new(Sort::Real, "p0")),
            ("text".into(), Term::new(Sort::Text, "p1")),
        ]);
        assert_eq!(
            bindings(&names, "((m0 (- (/ 1.0 3.0))))\n((m1 \"a\"\"))\"))").as_deref(),
            Some("number=-(/ 1.0 3.0), text=\"a\"\"))\"")
        );
        assert_eq!(bindings(&names, "((m0 1.0))"), None);
        assert_eq!(
            bindings(&names, "((m0 1.0))\n((m1 \"abc\"))\n(error)"),
            None
        );
    }
}
