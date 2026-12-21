//! The checks of the basic level: literal arguments, literal calls against
//! `requires` clauses, and values of typed names.

use brush_parser::ast::{SimpleCommand, Word};
use lucash_syntax::{TypedFunction, types::Type};

use crate::{
    Diagnostic, Script,
    aliases::{self, Aliases},
    annotations, calls,
    commands::Commands,
    contract_calls, expression_types,
    inference::{TypeContext, may_convert},
    literals,
    located_contract::LocatedContract,
    modules, name_types, narrowing, typed_names,
    words::call_arguments,
};

/// Returns the errors of the basic level: each literal argument that does
/// not fit its parameter, each literal call that breaks a `requires`
/// clause of a function of the file or of a module that the file imports,
/// each value of the wrong type for a typed name, and each type that does
/// not resolve. A typed function of the file comes before a declared
/// command with its name.
pub fn basic_errors(
    script: &Script<'_>,
    found: &calls::Found<'_>,
    functions: &[TypedFunction],
    commands: &Commands,
) -> Vec<Diagnostic> {
    let (aliases, mut diagnostics) = aliases::collect(script, found);
    diagnostics.extend(annotations::errors(script, found, &aliases));
    let mut wasm = crate::wasm_imports::collect(script, found);
    diagnostics.append(&mut wasm.diagnostics);
    let mut return_types = lucash_syntax::return_types(script.source);
    return_types.extend(wasm.return_types());
    return_types.extend(commands.return_types());
    let context = type_context(found, functions, aliases, return_types);
    let mut callable = modules::imported_functions(script, found);
    callable.extend(wasm.functions.iter().cloned());
    let contracts = source_contracts(script, found, &callable, &context.aliases);
    callable.extend(functions.iter().cloned());
    callable.extend(commands.functions());
    let calls = Calls {
        file: script.name,
        source: script.source,
        functions: &callable,
        contracts: &contracts,
        context: &context,
        wasm: &wasm,
    };
    diagnostics.extend(
        found
            .commands
            .iter()
            .flat_map(|command| calls.check_call(command)),
    );
    diagnostics.extend(typed_names::literal_errors(script.name, found, &context));
    diagnostics.extend(expression_errors(script, found, &context));
    diagnostics.extend(typed_names::value_errors(script.name, found));
    diagnostics
}

/// Returns the errors in expressions: the type of the value of each
/// `const` or `var`, its operators, and each member that a value does not
/// have.
fn expression_errors(
    script: &Script<'_>,
    found: &calls::Found<'_>,
    context: &TypeContext,
) -> Vec<Diagnostic> {
    let regions = narrowing::regions(script.source);
    let mut diagnostics = expression_types::errors(script.name, found, &context.aliases, &regions);
    diagnostics.extend(crate::missing_members::errors(
        script, found, context, &regions,
    ));
    diagnostics
}

/// Returns the contracts of the calls of a script: each contract of a
/// module that the script imports comes before the contracts of the file.
pub fn source_contracts(
    script: &Script<'_>,
    found: &calls::Found<'_>,
    imported: &[TypedFunction],
    aliases: &Aliases,
) -> Vec<LocatedContract> {
    let local = lucash_syntax::contract::contracts(script.source)
        .into_iter()
        .filter(|contract| {
            !imported
                .iter()
                .any(|function| function.name == contract.name)
        })
        .map(|contract| LocatedContract {
            contract: modules::in_aliases(aliases, contract),
            file: None,
        });
    modules::imported_contracts(script, found)
        .into_iter()
        .map(|(contract, file)| LocatedContract {
            contract,
            file: Some(file),
        })
        .chain(local)
        .collect()
}

/// Returns what lsc knows about the types of a script.
fn type_context(
    found: &calls::Found<'_>,
    functions: &[TypedFunction],
    aliases: Aliases,
    return_types: Vec<(String, String)>,
) -> TypeContext {
    let return_types = return_types
        .into_iter()
        .map(|(name, text)| {
            let returns = (!text.is_empty()).then(|| aliases.type_of(&text)).flatten();
            (name, returns)
        })
        .collect();
    let names = name_types::collect(found, functions, &aliases);
    TypeContext {
        aliases,
        return_types,
        names,
    }
}

/// The typed functions and the types that the calls of a script use.
struct Calls<'context> {
    file: &'context str,
    source: &'context str,
    functions: &'context [TypedFunction],
    contracts: &'context [LocatedContract],
    context: &'context TypeContext,
    wasm: &'context crate::wasm_imports::Imports,
}

impl Calls<'_> {
    /// Returns the errors of a call: each literal argument that does not
    /// fit its type, a call without the argument for its block, a call
    /// with the wrong number of arguments, and each `requires` clause that
    /// the literal arguments break.
    fn check_call(&self, command: &SimpleCommand) -> Vec<Diagnostic> {
        let mut errors = self.shape_errors(command);
        if errors.is_empty() {
            errors.extend(contract_calls::check(self.file, self.contracts, command));
            errors.extend(self.wasm.call_errors(self.file, command));
            errors.extend(
                self.wasm
                    .bare_call_errors(self.file, command, &self.context.aliases),
            );
        }
        errors
    }

    /// Returns the errors of the arguments of a call. A call with the wrong
    /// number of arguments gets only that error: its arguments are not at
    /// the positions that the caller meant, so their types tell nothing.
    fn shape_errors(&self, command: &SimpleCommand) -> Vec<Diagnostic> {
        let Some(function) = self.function(command) else {
            return Vec::new();
        };
        let block = crate::block_calls::check(self.file, function, command);
        if block.is_none()
            && !self.wasm.binds(&function.name)
            && let Some(count) =
                crate::argument_count::check(self.file, self.source, function, command)
        {
            return vec![count];
        }
        let mut errors = self.argument_errors(function, command);
        errors.extend(block);
        errors
    }

    /// Returns the typed function or the declared command that a call
    /// runs.
    fn function(&self, command: &SimpleCommand) -> Option<&TypedFunction> {
        let name = command.word_or_name.as_ref()?;
        self.functions
            .iter()
            .find(|function| function.name == name.value.trim_end_matches('\r'))
    }

    fn argument_errors(
        &self,
        function: &TypedFunction,
        command: &SimpleCommand,
    ) -> Vec<Diagnostic> {
        call_arguments(command)
            .zip(&function.parameter_types)
            .zip(1..)
            .filter_map(|((argument, type_name), position)| {
                Some(((argument?, type_name), position))
            })
            .filter(|((word, _type_name), position)| !takes_empty_text(function, *position, word))
            .filter_map(|((word, type_name), position)| {
                let call = Call { function, position };
                call.check(self, type_name, word)
            })
            .collect()
    }
}

/// Returns `true` if the word is empty text for a parameter that takes it:
/// the parameter then gets its default value, or stays empty.
fn takes_empty_text(function: &TypedFunction, position: usize, word: &Word) -> bool {
    let takes_empty = position
        .checked_sub(1)
        .and_then(|index| function.takes_empty.get(index))
        .copied()
        .unwrap_or_default();
    takes_empty && brush_parser::unquote_str(word.value.trim_end_matches('\r')).is_empty()
}

struct Call<'function> {
    function: &'function TypedFunction,
    position: usize,
}

impl Call<'_> {
    fn check(&self, calls: &Calls<'_>, type_name: &str, word: &Word) -> Option<Diagnostic> {
        if type_name.starts_with("...") {
            return None;
        }
        let expected = calls.context.aliases.type_of(type_name)?;
        let reason = word_mismatch(calls.context, &expected, word.value.trim_end_matches('\r'))?;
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

/// Returns the reason why a word cannot convert to a type: a literal that
/// does not convert, or a word whose inferred type cannot convert.
pub fn word_mismatch(context: &TypeContext, expected: &Type, word: &str) -> Option<String> {
    if !word.contains(['$', '`']) {
        return literals::mismatch(expected, &brush_parser::unquote_str(word));
    }
    let inferred = context.word_type(word)?;
    (!may_convert(&inferred, expected)).then(|| format!("`{word}` is {}", inferred.noun()))
}
