//! The gate: lucash runs no line of a strict file that has type errors.

use lsc::Level;

/// Returns the bash text to run for a program. For a strict program with
/// type errors, the text prints the errors and stops instead.
pub fn transform(text: &str) -> String {
    rejection(text).unwrap_or_else(|| lucash_syntax::translate_in_session(text))
}

fn rejection(text: &str) -> Option<String> {
    if lsc::level(text) != Level::Strict {
        return None;
    }
    let diagnostics = lsc::check("", text);
    if diagnostics.is_empty() {
        return None;
    }
    let mut lines: Vec<String> = diagnostics
        .iter()
        .map(|diagnostic| {
            let detail = single_quoted(&diagnostic.to_string());
            format!("printf '%s%s\\n' \"${{BASH_SOURCE[0]:-$0}}\" {detail} >&2")
        })
        .collect();
    let count = match diagnostics.len() {
        1 => String::from("1 type error"),
        count => format!("{count} type errors"),
    };
    lines.push(format!(
        "printf 'lucash: %s is strict and has %s. No line ran.\\n' \"${{BASH_SOURCE[0]:-$0}}\" '{count}' >&2"
    ));
    lines.push(String::from("[[ $- == *i* ]] && return 2"));
    lines.push(String::from("exit 2\n"));
    Some(lines.join("\n"))
}

fn single_quoted(text: &str) -> String {
    format!("'{}'", text.replace('\'', "'\\''"))
}
