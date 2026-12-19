//! The checks of the basic level: literal arguments, literal calls against
//! `requires` clauses, and values of typed names.

use brush_parser::ast::{SimpleCommand, Word};
use lucash_syntax::{TypedFunction, types::is_number};

use crate::{
    Diagnostic, Script, arguments, calls, commands::Commands, contract_calls, modules, typed_names,
};

/// Returns the errors of the basic level: each literal argument that does
/// not fit its parameter, each literal call that breaks a `requires`
/// clause, and each value of the wrong type for a typed name. A typed
/// function of the file comes before a declared command with its name.
pub fn basic_errors(
    script: &Script<'_>,
    found: &calls::Found<'_>,
    functions: &[TypedFunction],
    commands: &Commands,
) -> Vec<Diagnostic> {
    let (file, source) = (script.name, script.source);
    let contracts = lucash_syntax::contract::contracts(source);
    let mut callable = functions.to_vec();
    callable.extend(modules::imported_functions(script, found));
    callable.extend(commands.functions());
    let mut diagnostics: Vec<Diagnostic> = found
        .commands
        .iter()
        .flat_map(|command| check_call(file, &callable, &contracts, command))
        .collect();
    let mut return_types = lucash_syntax::return_types(source);
    return_types.extend(commands.return_types());
    diagnostics.extend(typed_names::literal_errors(file, found, &return_types));
    diagnostics.extend(typed_names::value_errors(file, found));
    diagnostics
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
