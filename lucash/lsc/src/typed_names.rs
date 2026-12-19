//! Typed declaration commands in the translated bash. `local count: number
//! = 0` becomes `local count=0; __lucash_type local count 'number' …`.

use brush_parser::ast::{
    Assignment, AssignmentValue, CommandPrefixOrSuffixItem, SimpleCommand, Word,
};
use lucash_syntax::types::Type;

use crate::{Diagnostic, aliases::Aliases, calls::Found, strict::assigned_name};

/// A name that `__lucash_type` types, with its type and its line.
pub struct TypedName<'program> {
    /// The typed name.
    pub name: &'program str,
    /// The type, as text.
    pub type_text: String,
    /// The line of the declaration.
    pub line: usize,
}

/// Returns each name that a typed declaration command types.
pub fn typed_names<'program>(found: &Found<'program>) -> Vec<TypedName<'program>> {
    found
        .commands
        .iter()
        .filter_map(|command| {
            let command_name = command.word_or_name.as_ref()?;
            if command_name.value != "__lucash_type" {
                return None;
            }
            let mut words = crate::arguments(command).skip(1);
            let name = words.next()?;
            let type_text = brush_parser::unquote_str(&words.next()?.value);
            let line = command_name.loc.as_ref()?.start.line;
            Some(TypedName {
                name: name.value.as_str(),
                type_text,
                line,
            })
        })
        .collect()
}

/// Returns `true` if a typed declaration on the line types the name.
pub fn is_typed_on(typed: &[TypedName<'_>], name: &str, line: usize) -> bool {
    typed
        .iter()
        .any(|entry| entry.name == name && entry.line == line)
}

/// Returns an error for each literal value of the wrong type: in a typed
/// declaration, or in a later assignment to a typed name. The output of a
/// typed function has its return type, so `$(f …)` counts as a value of
/// that type. `return_types` holds the name and the resolved return type
/// of each typed function.
pub fn literal_errors(
    file: &str,
    found: &Found<'_>,
    aliases: &Aliases,
    return_types: &[(String, Option<Type>)],
) -> Vec<Diagnostic> {
    let typed = typed_names(found);
    found
        .commands
        .iter()
        .flat_map(|command| assignments_of(command))
        .filter_map(|(assignment, line, column)| {
            let name = assigned_name(assignment);
            let entry = typed
                .iter()
                .rfind(|entry| entry.name == name && entry.line <= line)?;
            let declared = aliases.type_of(&entry.type_text)?;
            let message = match scalar(assignment) {
                Some(text) => literal_error(name, &declared, &text)?,
                None => output_error(name, &declared, assignment, return_types)?,
            };
            Some(Diagnostic::at(file, line, column, message))
        })
        .collect()
}

/// Returns each assignment of a command with the place of its error: the
/// command name of a declaration command, or the assignment itself.
fn assignments_of(command: &SimpleCommand) -> Vec<(&Assignment, usize, usize)> {
    let declaration = command
        .word_or_name
        .as_ref()
        .and_then(|name| name.loc.as_ref());
    let prefix = command.prefix.iter().flat_map(|list| list.0.iter());
    let items = prefix.chain(command.suffix.iter().flat_map(|list| list.0.iter()));
    items
        .filter_map(|item| match item {
            CommandPrefixOrSuffixItem::AssignmentWord(assignment, _word) => Some(assignment),
            CommandPrefixOrSuffixItem::Word(_)
            | CommandPrefixOrSuffixItem::IoRedirect(_)
            | CommandPrefixOrSuffixItem::ProcessSubstitution(..) => None,
        })
        .map(|assignment| {
            let start = declaration.map_or(&assignment.loc.start, |span| &span.start);
            (assignment, start.line, start.column)
        })
        .collect()
}

/// Returns the literal text of a scalar value, or `None` for a value with
/// an expansion, which only the runtime can check.
fn scalar(assignment: &Assignment) -> Option<String> {
    let AssignmentValue::Scalar(Word { value, .. }) = &assignment.value else {
        return None;
    };
    (!value.contains(['$', '`'])).then(|| brush_parser::unquote_str(value))
}

/// Returns an error for a value `$(f …)` whose function returns another
/// type. Any output fits a type that takes all text.
fn output_error(
    name: &str,
    declared: &Type,
    assignment: &Assignment,
    return_types: &[(String, Option<Type>)],
) -> Option<String> {
    let AssignmentValue::Scalar(Word { value, .. }) = &assignment.value else {
        return None;
    };
    let inner = value
        .trim_matches('"')
        .strip_prefix("$(")?
        .strip_suffix(')')?;
    let function = inner.split_whitespace().next()?;
    let (_name, returns) = return_types
        .iter()
        .find(|(known, _type)| known == function)?;
    let returns = returns.as_ref()?;
    let differs = !declared.accepts_all_text() && *returns != Type::Boolean && returns != declared;
    differs.then(|| {
        format!(
            "`{name}` must be {}, but `{function}` returns {}",
            declared.noun(),
            returns.noun()
        )
    })
}

fn literal_error(name: &str, declared: &Type, text: &str) -> Option<String> {
    let reason = crate::literals::mismatch(declared, text)?;
    Some(format!(
        "`{name}` must be {}, but {reason}",
        declared.noun()
    ))
}

/// Returns an error for each `const` or `var` value that is not an
/// expression. The runtime cannot read such a value either, so lsc reports
/// it before the run.
pub fn value_errors(file: &str, found: &Found<'_>) -> Vec<Diagnostic> {
    found
        .commands
        .iter()
        .filter_map(|command| {
            let command_name = command.word_or_name.as_ref()?;
            if command_name.value != "__lucash_declare" {
                return None;
            }
            let mut words = crate::arguments(command).skip(1);
            let name = words.next()?;
            let value = brush_parser::unquote_str(&words.nth(1)?.value);
            let error = lucash_syntax::expression::parse(&value).err()?;
            let start = &command_name.loc.as_ref()?.start;
            let message = format!("cannot read the value of `{}`: {error}", name.value);
            Some(Diagnostic::at(file, start.line, start.column, message))
        })
        .collect()
}
