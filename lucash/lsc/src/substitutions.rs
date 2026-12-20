//! The strong rules inside command substitutions. The parser keeps the
//! text of `$( … )` as a string, so lsc parses each text by itself.

use brush_parser::ast::Word;

use crate::{Diagnostic, calls, expansions, parse, strong, words::all_words};

/// Returns the errors of the strong rules in the text of each command
/// substitution of a program, at any depth. Each error is at the start of
/// the outer word.
pub fn check(file: &str, found: &calls::Found<'_>, names: &strong::Names<'_>) -> Vec<Diagnostic> {
    all_words(found)
        .into_iter()
        .flat_map(|word| word_errors(file, word, names))
        .collect()
}

fn word_errors(file: &str, word: &Word, names: &strong::Names<'_>) -> Vec<Diagnostic> {
    let Some(start) = word.loc.as_ref().map(|span| &span.start) else {
        return Vec::new();
    };
    expansions::substitutions(&word.value)
        .iter()
        .flat_map(|text| text_errors(file, text, names))
        .map(|diagnostic| diagnostic.moved_to(start.line, start.column))
        .collect()
}

fn text_errors(file: &str, text: &str, names: &strong::Names<'_>) -> Vec<Diagnostic> {
    let Ok(program) = parse(text) else {
        return Vec::new();
    };
    let found = calls::walk(&program);
    let mut errors = strong::check(file, &found, names);
    errors.extend(check(file, &found, names));
    errors
}
