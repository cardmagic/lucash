//! The strong rules inside command substitutions. The parser keeps the
//! text of `$( … )` as a string, so lsc parses each text by itself.

use std::collections::BTreeSet;

use brush_parser::ast::Word;

use crate::{Diagnostic, calls, expansions, parse, strong, words::all_words};

/// Returns the errors of the strong rules in the text of each command
/// substitution of a program, at any depth. Each error is at the start of
/// the outer word.
pub fn check(file: &str, found: &calls::Found<'_>, numbers: &BTreeSet<&str>) -> Vec<Diagnostic> {
    all_words(found)
        .into_iter()
        .flat_map(|word| word_errors(file, word, numbers))
        .collect()
}

fn word_errors(file: &str, word: &Word, numbers: &BTreeSet<&str>) -> Vec<Diagnostic> {
    let Some(start) = word.loc.as_ref().map(|span| &span.start) else {
        return Vec::new();
    };
    expansions::substitutions(&word.value)
        .iter()
        .flat_map(|text| text_errors(file, text, numbers))
        .map(|diagnostic| diagnostic.moved_to(start.line, start.column))
        .collect()
}

fn text_errors(file: &str, text: &str, numbers: &BTreeSet<&str>) -> Vec<Diagnostic> {
    let Ok(program) = parse(text) else {
        return Vec::new();
    };
    let found = calls::walk(&program);
    let mut errors = strong::check(file, &found, numbers);
    errors.extend(check(file, &found, numbers));
    errors
}
