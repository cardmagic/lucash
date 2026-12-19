//! The import rule of the strong level: each module that a strong file
//! imports is strict or strong.

use std::{io::ErrorKind, path::PathBuf};

use brush_parser::ast::{CommandPrefixOrSuffixItem, SimpleCommand};

use crate::{Diagnostic, Level, Script, calls::Found, level, strong::at_word};

/// Returns an error for each import of a module that is not strict or
/// strong, or that lsc cannot read.
pub fn check(script: &Script<'_>, found: &Found<'_>) -> Vec<Diagnostic> {
    found
        .commands
        .iter()
        .filter(|command| {
            command
                .word_or_name
                .as_ref()
                .is_some_and(|name| name.value == "__lucash_import")
        })
        .filter_map(|command| import_error(script, command))
        .collect()
}

/// Checks one translated import. Its words are: file, line, specifier,
/// then the bindings.
fn import_error(script: &Script<'_>, command: &SimpleCommand) -> Option<Diagnostic> {
    let specifier_word = command
        .suffix
        .iter()
        .flat_map(|suffix| suffix.0.iter())
        .filter_map(|item| match item {
            CommandPrefixOrSuffixItem::Word(word) => Some(word),
            CommandPrefixOrSuffixItem::AssignmentWord(..)
            | CommandPrefixOrSuffixItem::IoRedirect(_)
            | CommandPrefixOrSuffixItem::ProcessSubstitution(..) => None,
        })
        .nth(2)?;
    let specifier = brush_parser::unquote_str(&specifier_word.value);
    let message = module_problem(script, &specifier)?;
    at_word(script.name, command.word_or_name.as_ref()?, message)
}

fn module_problem(script: &Script<'_>, specifier: &str) -> Option<String> {
    let module = script.path.parent().map_or_else(
        || PathBuf::from(specifier),
        |directory| directory.join(specifier),
    );
    match std::fs::read_to_string(&module) {
        Ok(text) if level(&text) >= Level::Strict => None,
        Ok(_) => Some(format!(
            "module \"{specifier}\" is not strict or strong; add `# typed: strict` to it"
        )),
        Err(error) if error.kind() == ErrorKind::NotFound => Some(format!(
            "cannot import \"{specifier}\": the file does not exist"
        )),
        Err(error) => Some(format!("cannot import \"{specifier}\": {error}")),
    }
}
