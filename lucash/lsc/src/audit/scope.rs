use std::collections::BTreeSet;

use brush_parser::ast::{Program, SimpleCommand};

use crate::{Diagnostic, calls, shell_variables::SHELL_VARIABLES, strict, words::invocation};

pub(super) fn check(file: &str, program: &Program) -> Vec<Diagnostic> {
    let script = calls::script_scope(program);
    let mut globals = BTreeSet::from(SHELL_VARIABLES);
    for command in script.commands {
        globals.extend(declarations(command));
        if command.word_or_name.is_none() {
            globals.extend(strict::assignments(command).map(strict::assigned_name));
        }
    }
    globals.extend(
        script
            .loops
            .iter()
            .map(|clause| clause.variable_name.as_str()),
    );
    let mut errors = Vec::new();
    let mut functions = script.functions;
    while let Some(definition) = functions.pop() {
        let body = calls::function_scope(definition);
        functions.extend(body.functions);
        errors.extend(function_errors(file, &body.commands, &globals));
    }
    errors
}

fn function_errors(
    file: &str,
    commands: &[&SimpleCommand],
    globals: &BTreeSet<&str>,
) -> Vec<Diagnostic> {
    let mut known = BTreeSet::new();
    let mut errors = Vec::new();
    for command in commands {
        if command.word_or_name.is_some() {
            known.extend(declarations(command));
            continue;
        }
        for assignment in strict::assignments(command) {
            let name = strict::assigned_name(assignment);
            if globals.contains(name) || !known.insert(name) {
                continue;
            }
            let start = &assignment.loc.start;
            let message = format!(
                "[missing-local] `{name}` can overwrite a caller’s variable or a global. Declare it with `local {name}`"
            );
            errors.push(Diagnostic::at(file, start.line, start.column, message));
        }
    }
    errors
}

fn declarations(command: &SimpleCommand) -> Vec<&str> {
    let Some((keyword, arguments)) = invocation(command) else {
        return Vec::new();
    };
    if !matches!(
        brush_parser::unquote_str(&keyword.value).as_str(),
        "local" | "declare" | "typeset" | "export" | "readonly"
    ) {
        return Vec::new();
    }
    let mut names = Vec::new();
    for argument in arguments {
        let text = argument.value.as_str();
        if text.starts_with('-') {
            if text.contains(['p', 'f', 'F']) {
                return Vec::new();
            }
            continue;
        }
        if let Some(name) = text.split(['=', '[', '+']).next() {
            names.push(name.trim_matches(['\'', '"']));
        }
    }
    names
}
