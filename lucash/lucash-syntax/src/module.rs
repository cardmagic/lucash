//! Module lines: `import … from "…"`, and `export` in front of a lucash form.

use crate::{
    declaration::single_quoted,
    signature::{function_name, identifier},
};

const LOCATION: &str = "\"${BASH_SOURCE[0]:-$0}\" \"$LINENO\"";

/// Returns the bash line for an `import … from "path"` line, an
/// `import "./path.lsh"` line, or an `import "gh:owner/repo@range"` line,
/// or `None` for any other line, such as a command named `import` with a
/// file name.
pub fn import(line: &str) -> Option<String> {
    let text = line.trim_start();
    let indent = line.strip_suffix(text)?;
    let rest = text.strip_prefix("import ")?;
    let (binding_words, path) = match rest.rsplit_once(" from ") {
        Some((bindings, path)) => (binding_words(bindings.trim())?, quoted(path)?),
        None => (String::from("named"), module_file(quoted(rest)?)?),
    };
    Some(format!(
        "{indent}__lucash_import {LOCATION} {} {binding_words}",
        single_quoted(path)
    ))
}

fn quoted(text: &str) -> Option<&str> {
    text.trim().strip_prefix('"')?.strip_suffix('"')
}

/// Returns the path of an import without names, if it is a `./` or `../`
/// path to a `.lsh` file, a `gh:` or `git:` package, or a `std:` module.
/// Thus `import "shot.png"` stays a command.
fn module_file(path: &str) -> Option<&str> {
    if path.starts_with("gh:") || path.starts_with("git:") || path.starts_with("std:") {
        return Some(path);
    }
    let relative = path.starts_with("./") || path.starts_with("../");
    let lucash_file = std::path::Path::new(path)
        .extension()
        .is_some_and(|extension| extension == "lsh");
    (relative && lucash_file).then_some(path)
}

fn binding_words(bindings: &str) -> Option<String> {
    match bindings.strip_prefix("* as ") {
        Some(name) => Some(format!("namespace {}", identifier(name.trim())?)),
        None => Some(format!("named {}", named_bindings(bindings)?)),
    }
}

/// Returns the names that an `import … from` line binds in its file: each
/// named import, or its `as` name, and `ns.` for `import * as ns`.
pub fn bound_names(line: &str) -> Vec<String> {
    let Some((bindings, _path)) = line
        .trim_start()
        .strip_prefix("import ")
        .and_then(|rest| rest.rsplit_once(" from "))
    else {
        return Vec::new();
    };
    let bindings = bindings.trim();
    if let Some(name) = bindings.strip_prefix("* as ") {
        return identifier(name.trim())
            .map(|name| vec![format!("{name}.")])
            .unwrap_or_default();
    }
    named_bindings(bindings)
        .map(|words| {
            words
                .split(' ')
                .map(|word| word.rsplit_once(':').map_or(word, |(_name, alias)| alias))
                .map(str::to_owned)
                .collect()
        })
        .unwrap_or_default()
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
            function_name(name.trim())?,
            function_name(alias.trim())?
        )),
        None => function_name(text).map(str::to_owned),
    }
}
