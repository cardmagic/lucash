use std::collections::BTreeSet;

use brush_parser::{
    SourceSpan,
    ast::{Program, SimpleCommand},
};

use crate::{
    Diagnostic,
    calls::{self, ScopeItem},
    strict,
    words::invocation,
};

mod arithmetic;

pub(super) fn check(file: &str, program: &Program) -> Vec<Diagnostic> {
    let mut errors = Vec::new();
    let mut globals = BTreeSet::new();
    let mut functions = Vec::new();
    for item in calls::script_scope(program) {
        match item {
            ScopeItem::Function(definition) => functions.push(definition),
            ScopeItem::Command(command) if command.word_or_name.is_some() => {
                globals.extend(declarations(command, Scope::Script));
            }
            ScopeItem::Command(_) | ScopeItem::Loop(_) | ScopeItem::Arithmetic(..) => {
                match writes(file, &item) {
                    Ok(assignments) => {
                        globals.extend(assignments.into_iter().map(|(name, _)| name));
                    }
                    Err(note) => errors.push(note),
                }
            }
        }
    }
    while let Some(definition) = functions.pop() {
        let mut known = BTreeSet::new();
        for item in calls::function_scope(definition) {
            match item {
                ScopeItem::Function(inner) => functions.push(inner),
                ScopeItem::Command(command) if command.word_or_name.is_some() => {
                    known.extend(declarations(command, Scope::Function));
                }
                ScopeItem::Command(_) | ScopeItem::Loop(_) | ScopeItem::Arithmetic(..) => {
                    errors.extend(missing_locals(file, &item, &globals, &mut known));
                }
            }
        }
    }
    errors
}

fn missing_locals(
    file: &str,
    item: &ScopeItem<'_>,
    globals: &BTreeSet<String>,
    known: &mut BTreeSet<String>,
) -> Vec<Diagnostic> {
    let mut errors = Vec::new();
    let assignments = match writes(file, item) {
        Ok(assignments) => assignments,
        Err(note) => return vec![note],
    };
    for (name, span) in assignments {
        if globals.contains(&name) || known.contains(&name) {
            continue;
        }
        let message = format!(
            "[missing-local] `{name}` can overwrite a caller’s variable or a global. Declare it with `local {name}`"
        );
        known.insert(name);
        errors.push(Diagnostic::at(
            file,
            span.start.line,
            span.start.column,
            message,
        ));
    }
    errors
}

fn writes<'program>(
    file: &str,
    item: &ScopeItem<'program>,
) -> Result<Vec<(String, &'program SourceSpan)>, Diagnostic> {
    Ok(match item {
        ScopeItem::Command(command) => strict::assignments(command)
            .map(|assignment| {
                (
                    strict::raw_assigned_name(assignment).to_owned(),
                    &assignment.loc,
                )
            })
            .collect(),
        ScopeItem::Loop(clause) => vec![(clause.variable_name.clone(), &clause.loc)],
        ScopeItem::Arithmetic(expression, location) => arithmetic::writes(&expression.value)
            .ok_or_else(|| {
                let start = &location.start;
                let message =
                    "[missing-local] could not determine writes in this arithmetic expression";
                Diagnostic::at(file, start.line, start.column, message.to_owned()).into_note()
            })?
            .into_iter()
            .map(|name| (name, *location))
            .collect(),
        ScopeItem::Function(_) => Vec::new(),
    })
}

#[derive(Clone, Copy)]
enum Scope {
    Script,
    Function,
}

fn declarations(command: &SimpleCommand, scope: Scope) -> Vec<String> {
    let Some((keyword, arguments)) = invocation(command) else {
        return Vec::new();
    };
    let keyword = brush_parser::unquote_str(&keyword.value);
    match keyword.as_str() {
        "local" | "declare" | "typeset" => {}
        "export" | "readonly" if matches!(scope, Scope::Script) => {}
        _ => return Vec::new(),
    }
    let mut names = Vec::new();
    for argument in arguments {
        let text = argument.value.as_str();
        let option = brush_parser::unquote_str(text);
        if option.starts_with('-') {
            if option.contains(['p', 'f', 'F'])
                || (matches!(scope, Scope::Function) && option.contains('g'))
            {
                return Vec::new();
            }
            continue;
        }
        if let Some(name) = text.split(['=', '[', '+']).next() {
            names.push(brush_parser::unquote_str(name));
        }
    }
    names
}

#[cfg(test)]
mod tests;
