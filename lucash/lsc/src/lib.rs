//! The lucash type checker: finds type errors before a script runs.

use std::{
    collections::BTreeSet,
    io::{BufReader, Write},
    path::Path,
};

pub use lucash_lv::settings::Mode;
use lucash_syntax::TypedFunction;

use words::arguments;

pub use dependencies::dependencies;
pub use diagnostic::Diagnostic;
pub use level::{Level, level};
pub use project::project_level;

mod aliases;
mod annotations;
mod argument_count;
mod audit;
mod basic;
mod block_calls;
mod block_columns;
mod calls;
mod check_files;
mod clause_comparison;
mod commands;
mod conditions;
mod contract_calls;
mod contract_names;
mod declaration_file;
mod dependencies;
mod diagnostic;
mod expansions;
mod expect;
mod expression_types;
mod forms;
mod generated;
mod imports;
mod inference;
mod integer_types;
mod level;
mod literals;
mod located_contract;
mod missing_exports;
mod missing_members;
mod module_resolution;
mod modules;
mod name_types;
mod narrowing;
mod needs;
mod numbers;
mod operator_types;
mod options;
mod packages;
mod project;
mod shell_variables;
mod strict;
mod strict_positionals;
mod strict_reads;
mod strong;
mod substitutions;
mod typed_names;
mod unset_names;
mod verify;
mod verify_calls;
mod verify_domain;
mod verify_encode;
mod verify_model;
mod verify_numbers;
mod verify_paths;
mod verify_solver;
mod verify_strings;
mod verify_subset;
#[cfg(test)]
mod wasm_import_tests;
mod wasm_imports;
mod word_count;
mod words;

#[cfg(test)]
mod block_tests;
#[cfg(test)]
mod command_tests;
#[cfg(test)]
mod condition_tests;
#[cfg(test)]
mod contract_tests;
#[cfg(test)]
mod declaration_contract_tests;
#[cfg(test)]
mod declaration_tests;
#[cfg(test)]
mod dependency_tests;
#[cfg(test)]
mod expect_tests;
#[cfg(test)]
mod expression_type_tests;
#[cfg(test)]
mod fold_tests;
#[cfg(test)]
mod import_tests;
#[cfg(test)]
mod imported_contract_tests;
#[cfg(test)]
mod inference_tests;
#[cfg(test)]
mod level_tests;
#[cfg(test)]
mod narrowing_tests;
#[cfg(test)]
mod needs_tests;
#[cfg(test)]
mod operator_type_tests;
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
mod type_tests;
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

/// Returns the type errors in a script. The check reads `${name@J}` as an
/// expansion, as the lucash runtime does.
pub fn check_script(script: &Script<'_>) -> Vec<Diagnostic> {
    check_with_solver(script, None)
}

fn check_with_solver(
    script: &Script<'_>,
    solver: Option<&mut verify_solver::Solver>,
) -> Vec<Diagnostic> {
    brush_parser::lucash::enable_json_transform();
    let Script {
        name: file, source, ..
    } = *script;
    let project = match project_level(script.path) {
        Ok(level) => level,
        Err(message) => return vec![Diagnostic::in_file(file, message)],
    };
    let level = level::level(source).max(script.floor).max(project);
    if level == Level::Off {
        return verify::below_strong(file, solver);
    }
    if declaration_file::is_declaration_file(script.path) {
        return declaration_file::check(script);
    }
    let functions = lucash_syntax::typed_functions(source);
    let contract_errors = contract_names::check(file, source);
    let translated = lucash_syntax::translate(source);
    let program = match parse(&translated) {
        Ok(program) => program,
        Err(error) => return unparsed(file, source, &error, contract_errors),
    };
    let found = calls::walk(&program);
    let imported = (level >= Level::Strict)
        .then(|| unset_names::import_names(script, &found))
        .flatten();
    let parts = (&program, &found, functions.as_slice(), translated.as_str());
    let checked = normal_checks(script, parts, level, imported.as_ref());
    let mut diagnostics = block_columns::restore(source, &translated, checked);
    diagnostics.extend(contract_errors);
    if let Some(solver) = solver
        && !expect::has_unexpected(source, &diagnostics)
    {
        diagnostics.extend(verify::check(script, (&found, &program), level, solver));
    }
    let mut diagnostics = expect::apply(file, source, diagnostics);
    diagnostics.sort();
    diagnostics
}

/// A program, its parts, its typed functions, and its translated bash.
type Parts<'parts, 'program> = (
    &'parts brush_parser::ast::Program,
    &'parts calls::Found<'program>,
    &'parts [TypedFunction],
    &'parts str,
);

/// Returns the errors of the checks of each level. `translated` is the
/// bash of the script, and `imported` holds the names that the imports of
/// the script give it, or `None` if lsc cannot see them.
fn normal_checks(
    script: &Script<'_>,
    (program, found, functions, translated): Parts<'_, '_>,
    level: Level,
    imported: Option<&BTreeSet<String>>,
) -> Vec<Diagnostic> {
    let file = script.name;
    let source = script.source;
    let commands = commands::load(script, found);
    let mut diagnostics = basic::basic_errors(script, found, functions, &commands);
    diagnostics.extend(commands.diagnostics);
    diagnostics.extend(needs::check(file, source));
    diagnostics.extend(conditions::check(file, source));
    diagnostics.extend(packages::check(script, found));
    diagnostics.extend(missing_exports::check(script, found));
    if level >= Level::Strict {
        diagnostics.extend(strict::check(script, found, functions, imported));
        let parts = (program, found, translated);
        diagnostics.extend(unset_names::check(script, parts, level, imported));
    }
    if level >= Level::Strong {
        diagnostics.extend(strong::errors(script, found, functions));
    }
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

/// Runs the command line of `lsc`.
///
/// Writes each diagnostic to `output`, and returns the exit status: 0
/// when there are no errors, 1 when a file has errors or cannot be
/// read, and 2 when the command line is not valid. `environment_level` is
/// the value of `LUCASH_LEVEL`.
pub fn run(
    arguments: &[String],
    environment_level: Option<&str>,
    output: &mut dyn Write,
    errors: &mut dyn Write,
) -> u8 {
    match options::parse(arguments, environment_level) {
        Ok(options::Action::Check(parsed)) => check_files::check_files(&parsed, output, errors),
        Ok(options::Action::Help) => {
            let _ = writeln!(output, "{}", options::USAGE);
            0
        }
        Ok(options::Action::Version) => {
            let _ = writeln!(output, "lsc {}", env!("CARGO_PKG_VERSION"));
            0
        }
        Err(message) => {
            let _ = writeln!(errors, "{message}");
            2
        }
    }
}
