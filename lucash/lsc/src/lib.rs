//! The lucash type checker: finds type errors before a script runs.

use std::{
    io::{BufReader, Write},
    path::Path,
};

use brush_parser::ast::{CommandPrefixOrSuffixItem, SimpleCommand, Word};
pub use lucash_lv::settings::Mode;
use lucash_syntax::{TypedFunction, types::is_number};

pub use diagnostic::Diagnostic;
pub use level::{Level, level};
pub use project::project_level;

mod calls;
mod contract_calls;
mod contract_names;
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
mod packages;
mod project;
mod strict;
mod strict_reads;
mod strong;
mod substitutions;
mod typed_names;
mod words;

#[cfg(test)]
mod contract_tests;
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
mod strict_reads_tests;
#[cfg(test)]
mod strict_tests;
#[cfg(test)]
mod strong_forms_tests;
#[cfg(test)]
mod strong_tests;
#[cfg(test)]
mod tests;
#[cfg(test)]
mod typed_local_tests;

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
    /// How a package import gets its package. `lsc` uses `Mode::ReadOnly`:
    /// only the lockfile and the cache, and no writes.
    pub packages: Mode,
}

/// Returns the type errors in a lucash script. `file` is the name in each
/// error and the path of the script.
pub fn check(file: &str, source: &str) -> Vec<Diagnostic> {
    check_script(&Script {
        name: file,
        path: Path::new(file),
        source,
        floor: Level::Off,
        packages: Mode::ReadOnly,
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
    let contract_errors = contract_names::check(file, source);
    let program = match parse(&lucash_syntax::translate(source)) {
        Ok(program) => program,
        Err(error) => return unparsed(file, source, &error, contract_errors),
    };
    let found = calls::walk(&program);
    let mut diagnostics = basic_errors(script, &found, &functions);
    diagnostics.extend(contract_errors);
    diagnostics.extend(packages::check(script, &found));
    if level >= Level::Strict {
        diagnostics.extend(strict::check(file, &found, &functions));
    }
    if level >= Level::Strong {
        diagnostics.extend(strong_errors(script, &found, &functions));
    }
    let mut diagnostics = expect::apply(file, source, diagnostics);
    diagnostics.sort();
    diagnostics
}

/// Returns the errors of the basic level: each literal argument that does
/// not fit its parameter, each literal call that breaks a `requires`
/// clause, and each value of the wrong type for a typed name.
fn basic_errors(
    script: &Script<'_>,
    found: &calls::Found<'_>,
    functions: &[TypedFunction],
) -> Vec<Diagnostic> {
    let (file, source) = (script.name, script.source);
    let contracts = lucash_syntax::contract::contracts(source);
    let mut callable = functions.to_vec();
    callable.extend(modules::imported_functions(script, found));
    let mut diagnostics: Vec<Diagnostic> = found
        .commands
        .iter()
        .flat_map(|command| check_call(file, &callable, &contracts, command))
        .collect();
    let return_types = lucash_syntax::return_types(source);
    diagnostics.extend(typed_names::literal_errors(file, found, &return_types));
    diagnostics.extend(typed_names::value_errors(file, found));
    diagnostics
}

/// Returns the errors of the strong rules.
fn strong_errors(
    script: &Script<'_>,
    found: &calls::Found<'_>,
    functions: &[TypedFunction],
) -> Vec<Diagnostic> {
    let numbers = numbers::number_names(found, functions);
    let mut diagnostics = strong::check(script.name, found, &numbers);
    diagnostics.extend(substitutions::check(script.name, found, &numbers));
    diagnostics.extend(imports::check(script, found));
    diagnostics
}

/// Returns the errors of a script whose bash does not parse. A contract
/// error, such as a signature without its `{`, explains the parse error
/// better, so it comes instead of the parse error.
fn unparsed(
    file: &str,
    source: &str,
    error: &brush_parser::ParseError,
    contract_errors: Vec<Diagnostic>,
) -> Vec<Diagnostic> {
    if contract_errors.is_empty() {
        return vec![Diagnostic::in_file(file, error.to_string())];
    }
    let mut diagnostics = expect::apply(file, source, contract_errors);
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
                    packages: Mode::ReadOnly,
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

/// Returns the errors of a call: each literal argument that does not fit
/// its type, and each `requires` clause that the literal arguments break.
fn check_call(
    file: &str,
    functions: &[TypedFunction],
    contracts: &[lucash_syntax::contract::Contract],
    command: &SimpleCommand,
) -> Vec<Diagnostic> {
    let mut errors = argument_errors(file, functions, command);
    if errors.is_empty() {
        errors.extend(contract_calls::check(file, contracts, command));
    }
    errors
}

fn argument_errors(
    file: &str,
    functions: &[TypedFunction],
    command: &SimpleCommand,
) -> Vec<Diagnostic> {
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
