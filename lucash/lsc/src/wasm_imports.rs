//! Reads and validates numeric WebAssembly imports, without executing code.

use brush_parser::ast::{
    Command, CommandPrefixOrSuffixItem, CompoundListItem, Program, SeparatorOperator, SimpleCommand,
};
use lucash_lv::resolve::ResolvedModule;
use lucash_syntax::{
    TypedFunction,
    expression::{self, Expression, TemplatePart},
    types::Type,
    wasm_declaration::{self, WasmFunction},
};
use lucash_wasm::ValidatedModule;

use crate::{
    Diagnostic, Script,
    aliases::Aliases,
    calls::Found,
    modules::{self, Import},
    strong::at_word,
};

#[derive(Default)]
pub struct Imports {
    pub functions: Vec<TypedFunction>,
    pub diagnostics: Vec<Diagnostic>,
}

/// Validates the authenticated bytes, never re-reading the package paths.
pub fn validated_functions(module: &[u8], declaration: &[u8]) -> Result<Vec<WasmFunction>, String> {
    let text = std::str::from_utf8(declaration).map_err(|error| error.to_string())?;
    let functions = wasm_declaration::parse(text)?;
    let signatures: Vec<_> = functions
        .iter()
        .map(|function| (function.name.as_str(), function.parameters.len()))
        .collect();
    ValidatedModule::new(module, &signatures)?;
    Ok(functions)
}

/// Returns the validated functions and import diagnostics of a script's extensions.
pub fn collect(script: &Script<'_>, found: &Found<'_>) -> Imports {
    let mut result = Imports::default();
    for import in modules::imports(found) {
        let Ok(ResolvedModule::Wasm {
            module_bytes,
            declaration_bytes,
            ..
        }) = modules::resolved_module(script, &import.specifier)
        else {
            continue;
        };
        match validated_functions(&module_bytes, &declaration_bytes) {
            Ok(functions) => bind(script, &import, &functions, &mut result),
            Err(reason) => {
                let message = format!("cannot import \"{}\": {reason}", import.specifier);
                result
                    .diagnostics
                    .extend(at_word(script.name, import.word, message));
            }
        }
    }
    result
}

fn bind(
    script: &Script<'_>,
    import: &Import<'_>,
    functions: &[WasmFunction],
    result: &mut Imports,
) {
    let exported: Vec<_> = functions
        .iter()
        .map(|function| function.name.clone())
        .collect();
    for (name, local) in import.names(&exported) {
        if let Some(function) = functions.iter().find(|function| function.name == name) {
            result.functions.push(function.typed_function(local));
        } else {
            let message = format!(
                "WebAssembly module \"{}\" does not export `{name}`",
                import.specifier
            );
            result
                .diagnostics
                .extend(at_word(script.name, import.word, message));
        }
    }
}

impl Imports {
    /// The numeric return types of all bound extension functions.
    pub fn return_types(&self) -> impl Iterator<Item = (String, String)> + '_ {
        self.functions
            .iter()
            .map(|function| (function.name.clone(), "integer".to_owned()))
    }

    /// Returns `true` if an extension import binds the name. The calls of
    /// such a name have their own check of the number of arguments.
    pub fn binds(&self, name: &str) -> bool {
        self.functions.iter().any(|function| function.name == name)
    }

    /// Checks a standalone typed declaration that directly captures an extension call.
    pub fn bare_call_errors(
        &self,
        file: &str,
        declaration: &SimpleCommand,
        aliases: &Aliases,
    ) -> Vec<Diagnostic> {
        if self.functions.is_empty() {
            return Vec::new();
        }
        let Some((command, expected)) = bare_capture(declaration) else {
            return Vec::new();
        };
        let Ok(program) = crate::parse(&command) else {
            return Vec::new();
        };
        let Some(call) = simple_call(&program) else {
            return Vec::new();
        };
        let Some(name) = &call.word_or_name else {
            return Vec::new();
        };
        if !self
            .functions
            .iter()
            .any(|function| function.name == name.value.trim_end_matches('\r'))
        {
            return Vec::new();
        }
        let mut errors = self.call_errors(file, call);
        errors.extend(output_error(
            file,
            name.value.trim_end_matches('\r'),
            &expected,
            aliases,
        ));
        let Some(location) = declaration
            .word_or_name
            .as_ref()
            .and_then(|word| word.loc.as_ref())
        else {
            return errors;
        };
        errors
            .into_iter()
            .map(|error| error.moved_to(location.start.line, location.start.column))
            .collect()
    }

    /// Each ordinary statically sized call must satisfy the fixed integer ABI.
    pub fn call_errors(&self, file: &str, command: &SimpleCommand) -> Vec<Diagnostic> {
        let Some(name) = &command.word_or_name else {
            return Vec::new();
        };
        let Some(function) = self
            .functions
            .iter()
            .find(|function| function.name == name.value.trim_end_matches('\r'))
        else {
            return Vec::new();
        };
        let words: Vec<_> = crate::arguments(command).collect();
        if words
            .iter()
            .any(|word| word.value.contains(['$', '`', '*', '?', '[', '{', '~']))
        {
            return Vec::new();
        }
        let expected = function.parameter_types.len();
        if words.len() != expected {
            return at_word(
                file,
                name,
                format!(
                    "`{}` expects {expected} numeric arguments, got {}",
                    function.name,
                    words.len()
                ),
            )
            .into_iter()
            .collect();
        }
        words
            .into_iter()
            .filter_map(|word| integer_error(file, word))
            .collect()
    }
}

fn integer_error(file: &str, word: &brush_parser::ast::Word) -> Option<Diagnostic> {
    let text = brush_parser::unquote_str(word.value.trim_end_matches('\r'));
    if wasm_declaration::integer_argument(&text).is_ok() {
        return None;
    }
    at_word(
        file,
        word,
        format!("WebAssembly argument `{text}` must be a signed i64 number"),
    )
}

/// Extracts only the new standalone bare capture form, not quoted templates.
fn bare_capture(declaration: &SimpleCommand) -> Option<(String, String)> {
    if declaration.word_or_name.as_ref()?.value != "__lucash_declare" {
        return None;
    }
    let mut words = crate::arguments(declaration).skip(2);
    let expected = brush_parser::unquote_str(&words.next()?.value);
    let text = brush_parser::unquote_str(&words.next()?.value);
    if !text.trim_start().starts_with("$(") {
        return None;
    }
    let Expression::Template(parts) = expression::parse(&text).ok()? else {
        return None;
    };
    let mut items = parts.into_iter();
    let TemplatePart::Command(command) = items.next()? else {
        return None;
    };
    items.next().is_none().then_some((command, expected))
}

/// A direct call only: no pipeline, compound command or background task.
fn simple_call(program: &Program) -> Option<&SimpleCommand> {
    let [commands] = program.complete_commands.as_slice() else {
        return None;
    };
    let [CompoundListItem(list, SeparatorOperator::Sequence)] = commands.0.as_slice() else {
        return None;
    };
    if !list.additional.is_empty() || list.first.bang || list.first.timed.is_some() {
        return None;
    }
    let [Command::Simple(call)] = list.first.seq.as_slice() else {
        return None;
    };
    (call.prefix.is_none()
        && call
            .suffix
            .iter()
            .flat_map(|suffix| &suffix.0)
            .all(|item| matches!(item, CommandPrefixOrSuffixItem::Word(_))))
    .then_some(call)
}

fn output_error(file: &str, name: &str, expected: &str, aliases: &Aliases) -> Option<Diagnostic> {
    let expected = aliases.type_of(expected)?;
    (!crate::inference::may_convert(&Type::Integer, &expected)).then(|| {
        Diagnostic::in_file(
            file,
            format!(
                "`{name}` returns an integer, which cannot convert to {}",
                expected.noun()
            ),
        )
    })
}
