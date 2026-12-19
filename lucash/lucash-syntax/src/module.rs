//! Module lines: `import … from "…"`, and `export` in front of a lucash form.

use crate::{declaration::single_quoted, signature::identifier};

const LOCATION: &str = "\"${BASH_SOURCE[0]:-$0}\" \"$LINENO\"";

/// Returns the bash line for an `import … from "path"` line, or `None` for
/// any other line, such as a command named `import` without `from`.
pub fn import(line: &str) -> Option<String> {
    let text = line.trim_start();
    let indent = line.strip_suffix(text)?;
    let (bindings, path) = text.strip_prefix("import ")?.rsplit_once(" from ")?;
    let path = path.trim().strip_prefix('"')?.strip_suffix('"')?;
    let bindings = bindings.trim();
    let binding_words = match bindings.strip_prefix("* as ") {
        Some(name) => format!("namespace {}", identifier(name.trim())?),
        None => format!("named {}", named_bindings(bindings)?),
    };
    Some(format!(
        "{indent}__lucash_import {LOCATION} {} {binding_words}",
        single_quoted(path)
    ))
}

/// Splits an `export …` line into its indent and the form after `export`.
pub fn exported(line: &str) -> Option<(&str, &str)> {
    let text = line.trim_start();
    let indent = line.strip_suffix(text)?;
    Some((indent, text.strip_prefix("export ")?))
}

fn named_bindings(bindings: &str) -> Option<String> {
    let names = bindings.strip_prefix('{')?.strip_suffix('}')?;
    let words = names
        .split(',')
        .map(named_binding)
        .collect::<Option<Vec<_>>>()?;
    Some(words.join(" "))
}

fn named_binding(text: &str) -> Option<String> {
    let text = text.trim();
    match text.split_once(" as ") {
        Some((name, alias)) => Some(format!(
            "{}:{}",
            identifier(name.trim())?,
            identifier(alias.trim())?
        )),
        None => identifier(text).map(str::to_owned),
    }
}
