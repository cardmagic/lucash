//! The checks of the basic level: literal arguments, literal calls against
//! `requires` clauses, and values of typed names.

use brush_parser::ast::{SimpleCommand, Word};
use lucash_syntax::{TypedFunction, contract::Contract, types::Type};

use crate::{
    Diagnostic, Script, aliases, annotations, arguments, calls, contract_calls, literals, modules,
    typed_names,
};

/// Returns the errors of the basic level: each literal argument that does
/// not fit its parameter, each literal call that breaks a `requires`
/// clause, each value of the wrong type for a typed name, and each type
/// that does not resolve.
pub fn basic_errors(
    script: &Script<'_>,
    found: &calls::Found<'_>,
    functions: &[TypedFunction],
) -> Vec<Diagnostic> {
    let (aliases, mut diagnostics) = aliases::collect(script, found);
    diagnostics.extend(annotations::errors(script, found, &aliases));
    let mut callable = functions.to_vec();
    callable.extend(modules::imported_functions(script, found));
    let calls = Calls {
        file: script.name,
        functions: &callable,
        contracts: &lucash_syntax::contract::contracts(script.source),
        aliases: &aliases,
    };
    diagnostics.extend(
        found
            .commands
            .iter()
            .flat_map(|command| calls.check_call(command)),
    );
    let return_types: Vec<(String, Option<Type>)> = lucash_syntax::return_types(script.source)
        .into_iter()
        .map(|(name, text)| {
            (
                name,
                (!text.is_empty()).then(|| aliases.type_of(&text)).flatten(),
            )
        })
        .collect();
    diagnostics.extend(typed_names::literal_errors(
        script.name,
        found,
        &aliases,
        &return_types,
    ));
    diagnostics.extend(typed_names::value_errors(script.name, found));
    diagnostics
}

/// The typed functions and the types that the calls of a script use.
struct Calls<'context> {
    file: &'context str,
    functions: &'context [TypedFunction],
    contracts: &'context [Contract],
    aliases: &'context aliases::Aliases,
}

impl Calls<'_> {
    /// Returns the errors of a call: each literal argument that does not
    /// fit its type, and each `requires` clause that the literal arguments
    /// break.
    fn check_call(&self, command: &SimpleCommand) -> Vec<Diagnostic> {
        let mut errors = self.argument_errors(command);
        if errors.is_empty() {
            errors.extend(contract_calls::check(self.file, self.contracts, command));
        }
        errors
    }

    fn argument_errors(&self, command: &SimpleCommand) -> Vec<Diagnostic> {
        let Some(name) = &command.word_or_name else {
            return Vec::new();
        };
        let Some(function) = self
            .functions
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
                call.check(self, type_name, word)
            })
            .collect()
    }
}

struct Call<'function> {
    function: &'function TypedFunction,
    position: usize,
}

impl Call<'_> {
    fn check(&self, calls: &Calls<'_>, type_name: &str, word: &Word) -> Option<Diagnostic> {
        if type_name.starts_with("...") || word.value.contains(['$', '`']) {
            return None;
        }
        let expected = calls.aliases.type_of(type_name)?;
        let text = brush_parser::unquote_str(&word.value);
        let reason = literals::mismatch(&expected, &text)?;
        let start = &word.loc.as_ref()?.start;
        let message = format!(
            "argument {} of `{}` must be {}, but {reason}",
            self.position,
            self.function.name,
            expected.noun()
        );
        Some(Diagnostic::at(
            calls.file,
            start.line,
            start.column,
            message,
        ))
    }
}
