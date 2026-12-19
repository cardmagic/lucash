//! The lucash type checker: finds type errors before a script runs.

use std::io::{BufReader, Write};

use brush_parser::ast::{CommandPrefixOrSuffixItem, SimpleCommand, Word};
use lucash_syntax::{TypedFunction, types::is_number};

pub use diagnostic::Diagnostic;
pub use level::{Level, level};

mod calls;
mod diagnostic;
mod level;
mod strict;

#[cfg(test)]
mod strict_tests;
#[cfg(test)]
mod tests;

/// Returns the type errors in a lucash script.
pub fn check(file: &str, source: &str) -> Vec<Diagnostic> {
    let functions = lucash_syntax::typed_functions(source);
    let bash = lucash_syntax::translate(source);
    let options = brush_parser::ParserOptions::default();
    let program = match brush_parser::Parser::new(BufReader::new(bash.as_bytes()), &options)
        .parse_program()
    {
        Ok(program) => program,
        Err(error) => return vec![Diagnostic::in_file(file, error.to_string())],
    };
    let found = calls::walk(&program);
    let mut diagnostics: Vec<Diagnostic> = found
        .commands
        .iter()
        .flat_map(|command| check_call(file, &functions, command))
        .collect();
    if level::level(source) == level::Level::Strict {
        diagnostics.extend(strict::check(file, &found, &functions));
    }
    diagnostics.sort();
    diagnostics
}

/// Checks each file in `paths`, writes each type error to `output`, and
/// returns the exit status: 0 without errors, 1 with errors, and 2 without
/// files.
pub fn run(paths: &[String], output: &mut dyn Write, errors: &mut dyn Write) -> u8 {
    if paths.is_empty() {
        let _ = writeln!(errors, "usage: lsc FILE...");
        return 2;
    }
    let mut status = 0;
    for path in paths {
        match std::fs::read_to_string(path) {
            Ok(source) => {
                for diagnostic in check(path, &source) {
                    let _ = writeln!(output, "{diagnostic}");
                    status = 1;
                }
            }
            Err(error) => {
                let _ = writeln!(errors, "lsc: cannot read {path}: {error}");
                status = 1;
            }
        }
    }
    status
}

fn check_call(file: &str, functions: &[TypedFunction], command: &SimpleCommand) -> Vec<Diagnostic> {
    let Some(name) = &command.word_or_name else {
        return Vec::new();
    };
    let Some(function) = functions
        .iter()
        .find(|function| function.name == name.value)
    else {
        return Vec::new();
    };
    arguments(command)
        .zip(&function.parameter_types)
        .zip(1..)
        .filter_map(|((word, type_name), position)| {
            let call = Call { function, position };
            call.check(file, type_name, word)
        })
        .collect()
}

fn arguments(command: &SimpleCommand) -> impl Iterator<Item = &Word> {
    command.suffix.iter().flat_map(|suffix| {
        suffix.0.iter().filter_map(|item| match item {
            CommandPrefixOrSuffixItem::Word(word) => Some(word),
            CommandPrefixOrSuffixItem::IoRedirect(_)
            | CommandPrefixOrSuffixItem::AssignmentWord(..)
            | CommandPrefixOrSuffixItem::ProcessSubstitution(..) => None,
        })
    })
}

struct Call<'function> {
    function: &'function TypedFunction,
    position: usize,
}

impl Call<'_> {
    fn check(&self, file: &str, type_name: &str, word: &Word) -> Option<Diagnostic> {
        if type_name != "number" || word.value.contains(['$', '`']) {
            return None;
        }
        let text = brush_parser::unquote_str(&word.value);
        if is_number(&text) {
            return None;
        }
        let start = &word.loc.as_ref()?.start;
        let message = format!(
            "argument {} of `{}` must be a number, but \"{text}\" is not a number",
            self.position, self.function.name
        );
        Some(Diagnostic::at(file, start.line, start.column, message))
    }
}
