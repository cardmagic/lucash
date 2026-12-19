//! The lucash type checker: finds type errors before a script runs.

use std::{
    io::{BufReader, Write},
    path::Path,
};

use brush_parser::ast::{CommandPrefixOrSuffixItem, SimpleCommand, Word};
use lucash_syntax::{TypedFunction, types::is_number};

pub use diagnostic::Diagnostic;
pub use level::{Level, level};
pub use project::project_level;

mod calls;
mod declaration_file;
mod diagnostic;
mod expansions;
mod expect;
mod forms;
mod generated;
mod imports;
mod level;
mod modules;
mod numbers;
mod options;
mod project;
mod strict;
mod strong;
mod substitutions;
mod words;

#[cfg(test)]
mod declaration_tests;
#[cfg(test)]
mod expect_tests;
#[cfg(test)]
mod import_tests;
#[cfg(test)]
mod level_tests;
#[cfg(test)]
mod project_tests;
#[cfg(test)]
mod strict_tests;
#[cfg(test)]
mod strong_forms_tests;
#[cfg(test)]
mod strong_tests;
#[cfg(test)]
mod tests;

/// A script to check.
pub struct Script<'script> {
    /// The name of the script in each error.
    pub name: &'script str,
    /// The path of the script. Its imports resolve from the directory of
    /// this path.
    pub path: &'script Path,
    /// The text of the script.
    pub source: &'script str,
    /// The lowest level of the script. A directive can set a higher level,
    /// but not a lower one. `Level::Off` sets no floor.
    pub floor: Level,
}

/// Returns the type errors in a lucash script. `file` is the name in each
/// error and the path of the script.
pub fn check(file: &str, source: &str) -> Vec<Diagnostic> {
    check_script(&Script {
        name: file,
        path: Path::new(file),
        source,
        floor: Level::Off,
    })
}

/// Returns the type errors in a script.
pub fn check_script(script: &Script<'_>) -> Vec<Diagnostic> {
    let Script {
        name: file, source, ..
    } = *script;
    let project = match project_level(script.path) {
        Ok(level) => level,
        Err(message) => return vec![Diagnostic::in_file(file, message)],
    };
    let level = level::level(source).max(script.floor).max(project);
    if level == Level::Off {
        return Vec::new();
    }
    if declaration_file::is_declaration_file(script.path) {
        return declaration_file::check(script);
    }
    let functions = lucash_syntax::typed_functions(source);
    let program = match parse(&lucash_syntax::translate(source)) {
        Ok(program) => program,
        Err(error) => return vec![Diagnostic::in_file(file, error.to_string())],
    };
    let found = calls::walk(&program);
    let mut callable = functions.clone();
    callable.extend(modules::imported_functions(script.path, &found));
    let mut diagnostics: Vec<Diagnostic> = found
        .commands
        .iter()
        .flat_map(|command| check_call(file, &callable, command))
        .collect();
    if level >= Level::Strict {
        diagnostics.extend(strict::check(file, &found, &functions));
    }
    if level >= Level::Strong {
        let numbers = numbers::number_names(&found, &functions);
        diagnostics.extend(strong::check(file, &found, &numbers));
        diagnostics.extend(substitutions::check(file, &found, &numbers));
        diagnostics.extend(imports::check(script, &found));
    }
    let mut diagnostics = expect::apply(file, source, diagnostics);
    diagnostics.sort();
    diagnostics
}

/// Parses bash text into a program.
fn parse(bash: &str) -> Result<brush_parser::ast::Program, brush_parser::ParseError> {
    let options = brush_parser::ParserOptions::default();
    brush_parser::Parser::new(BufReader::new(bash.as_bytes()), &options).parse_program()
}

/// Checks each file of the command line.
///
/// Writes each type error to `output`, and returns the exit status: 0
/// without errors, 1 with errors, and 2 for a command line that is not
/// valid. `environment_level` is the value of `LUCASH_LEVEL`.
pub fn run(
    arguments: &[String],
    environment_level: Option<&str>,
    output: &mut dyn Write,
    errors: &mut dyn Write,
) -> u8 {
    let options = match options::parse(arguments, environment_level) {
        Ok(options) => options,
        Err(message) => {
            let _ = writeln!(errors, "{message}");
            return 2;
        }
    };
    let mut status = 0;
    for path in &options.paths {
        match std::fs::read_to_string(path) {
            Ok(source) => {
                let script = Script {
                    name: path,
                    path: Path::new(path),
                    source: &source,
                    floor: options.floor,
                };
                for diagnostic in check_script(&script) {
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
