//! Typed declaration commands in the translated bash. `local count: number
//! = 0` becomes `__lucash_value_count=0 __lucash_type local count 'number' …
//! value`, so the value is an assignment of `count` for each rule.

use brush_parser::ast::{
    Assignment, AssignmentName, AssignmentValue, CommandPrefixOrSuffixItem, SimpleCommand, Word,
};
use lucash_syntax::types::Type;

use crate::{Diagnostic, calls::Found, inference::TypeContext, strict::assigned_name};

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

/// Returns each name that `var` declares with a type. A `var` becomes
/// `__lucash_declare var NAME TYPE …`, and bash can assign to it later. A
/// `const` is read-only, so it gets no later assignment.
fn typed_vars<'program>(found: &Found<'program>) -> Vec<TypedName<'program>> {
    found
        .commands
        .iter()
        .filter_map(|command| {
            let command_name = command.word_or_name.as_ref()?;
            if command_name.value != "__lucash_declare" {
                return None;
            }
            let mut words = crate::arguments(command);
            if words.next()?.value != "var" {
                return None;
            }
            let name = words.next()?;
            let type_text = brush_parser::unquote_str(&words.next()?.value);
            let line = command_name.loc.as_ref()?.start.line;
            (!type_text.is_empty()).then_some(TypedName {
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
/// declaration, or in a later assignment to a typed name or a typed `var`. The output of a
/// typed function has its return type, so `$(f …)` counts as a value of
/// that type. `return_types` holds the name and the resolved return type
/// of each typed function.
pub fn literal_errors(file: &str, found: &Found<'_>, context: &TypeContext) -> Vec<Diagnostic> {
    let mut typed = typed_names(found);
    typed.extend(typed_vars(found));
    found
        .commands
        .iter()
        .flat_map(|command| assignments_of(command))
        .filter_map(|(assignment, line, column)| {
            let name = assigned_name(assignment);
            let entry = typed
                .iter()
                .rfind(|entry| entry.name == name && entry.line <= line)?;
            let declared = assigned_type(assignment, context.aliases.type_of(&entry.type_text)?)?;
            let message = output_error(name, &declared, assignment, &context.return_types)
                .or_else(|| value_error(name, &declared, assignment, context))?;
            Some(Diagnostic::at(file, line, column, message))
        })
        .collect()
}

/// Returns the type that an assignment must have: the declared type, or
/// for an element assignment such as `ports[web]=8080`, the type of an
/// element of the array or of a value of the record. An element of another
/// type gets no check.
fn assigned_type(assignment: &Assignment, declared: Type) -> Option<Type> {
    match &assignment.name {
        AssignmentName::VariableName(_name) => Some(declared),
        AssignmentName::ArrayElementName(_name, _index) => crate::inference::element_of(&declared),
    }
}

/// Returns each assignment of a command with the place of its error. An
/// argument of a declaration command has the place of the command name. A
/// prefix assignment, such as the value of a typed declaration, has its own
/// place, which is the place of the declaration in the source.
fn assignments_of(command: &SimpleCommand) -> Vec<(&Assignment, usize, usize)> {
    let declaration = command
        .word_or_name
        .as_ref()
        .and_then(|name| name.loc.as_ref());
    let prefix = command
        .prefix
        .iter()
        .flat_map(|list| list.0.iter())
        .filter_map(assignment_of)
        .map(|assignment| (assignment, &assignment.loc.start));
    let suffix = command
        .suffix
        .iter()
        .flat_map(|list| list.0.iter())
        .filter_map(assignment_of)
        .map(|assignment| {
            let start = declaration.map_or(&assignment.loc.start, |span| &span.start);
            (assignment, start)
        });
    prefix
        .chain(suffix)
        .map(|(assignment, start)| (assignment, start.line, start.column))
        .collect()
}

const fn assignment_of(item: &CommandPrefixOrSuffixItem) -> Option<&Assignment> {
    match item {
        CommandPrefixOrSuffixItem::AssignmentWord(assignment, _word) => Some(assignment),
        CommandPrefixOrSuffixItem::Word(_)
        | CommandPrefixOrSuffixItem::IoRedirect(_)
        | CommandPrefixOrSuffixItem::ProcessSubstitution(..) => None,
    }
}

/// Returns an error for a scalar value that cannot convert to the declared
/// type: a literal, or a word whose inferred type cannot convert.
fn value_error(
    name: &str,
    declared: &Type,
    assignment: &Assignment,
    context: &TypeContext,
) -> Option<String> {
    let AssignmentValue::Scalar(Word { value, .. }) = &assignment.value else {
        return None;
    };
    let reason = crate::basic::word_mismatch(context, declared, value)?;
    Some(format!(
        "`{name}` must be {}, but {reason}",
        declared.noun()
    ))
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
    let differs = !declared.accepts_all_text()
        && *returns != Type::Boolean
        && !lucash_syntax::types::assignable(returns, declared);
    differs.then(|| {
        format!(
            "`{name}` must be {}, but `{function}` returns {}",
            declared.noun(),
            returns.noun()
        )
    })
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
