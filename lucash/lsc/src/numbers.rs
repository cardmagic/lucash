//! The names that hold only numbers.

use std::collections::{BTreeMap, BTreeSet};

use brush_parser::ast::{
    Command, CommandPrefixOrSuffixItem, CompoundCommand, CompoundListItem, SimpleCommand,
};
use lucash_syntax::{TypedFunction, types::Type};

use crate::{
    aliases::Aliases,
    calls::Found,
    strict::{DECLARATION_COMMANDS, assigned_name},
};

/// Returns each name that the program declares only with the type `number`.
/// A name with one other declaration anywhere in the file is not a number.
pub fn number_names<'program>(
    found: &Found<'program>,
    functions: &[TypedFunction],
    aliases: &Aliases,
) -> BTreeSet<&'program str> {
    let mut only_numbers: BTreeMap<&str, bool> = BTreeMap::new();
    for (name, is_number) in declarations(found, functions, aliases) {
        let entry = only_numbers.entry(name).or_insert(true);
        *entry = *entry && is_number;
    }
    only_numbers
        .into_iter()
        .filter_map(|(name, is_number)| is_number.then_some(name))
        .collect()
}

/// Returns each name that a typed function binds to a `block` parameter.
pub fn block_names<'program>(
    found: &Found<'program>,
    functions: &[TypedFunction],
) -> BTreeSet<&'program str> {
    parameter_bindings(found, functions)
        .into_iter()
        .flat_map(|(binding, types)| declared_names(binding).into_iter().zip(types.iter()))
        .filter(|(_name, type_name)| *type_name == lucash_syntax::BLOCK_TYPE)
        .map(|(name, _type_name)| name)
        .collect()
}

fn declarations<'program>(
    found: &Found<'program>,
    functions: &[TypedFunction],
    aliases: &Aliases,
) -> Vec<(&'program str, bool)> {
    let bindings = parameter_bindings(found, functions);
    let typed = crate::typed_names::typed_names(found);
    let commands = found.commands.iter().flat_map(|command| {
        let parameter_types = bindings
            .iter()
            .find(|(binding, _types)| std::ptr::eq(*binding, *command))
            .map(|(_binding, types)| *types);
        let typed_here = typed_on_line(command, &typed);
        command_declarations(command, parameter_types, aliases)
            .into_iter()
            .filter(move |(name, _is_number)| !typed_here.contains(name))
    });
    let loops = found
        .loops
        .iter()
        .map(|clause| (clause.variable_name.as_str(), false));
    commands.chain(loops).collect()
}

/// Returns the names that a typed declaration types on the line of a plain
/// declaration command, such as `local count=0` before `__lucash_type`. The
/// type of `__lucash_type` counts, and the plain command does not.
fn typed_on_line<'program>(
    command: &SimpleCommand,
    typed: &[crate::typed_names::TypedName<'program>],
) -> Vec<&'program str> {
    let is_plain = command
        .word_or_name
        .as_ref()
        .is_some_and(|name| DECLARATION_COMMANDS.contains(&name.value.as_str()));
    let line = command
        .word_or_name
        .as_ref()
        .and_then(|name| name.loc.as_ref())
        .map(|span| span.start.line);
    typed
        .iter()
        .filter(|entry| is_plain && Some(entry.line) == line)
        .map(|entry| entry.name)
        .collect()
}

/// Returns the `local` command that binds the parameters of each typed
/// function, with the types of the parameters.
pub fn parameter_bindings<'program, 'functions>(
    found: &Found<'program>,
    functions: &'functions [TypedFunction],
) -> Vec<(&'program SimpleCommand, &'functions [String])> {
    found
        .functions
        .iter()
        .filter_map(|definition| {
            let function = crate::generated::typed_function(functions, &definition.fname.value)?;
            let binding = first_command(&definition.body.0)?;
            Some((binding, function.parameter_types.as_slice()))
        })
        .collect()
}

fn first_command(body: &CompoundCommand) -> Option<&SimpleCommand> {
    let CompoundCommand::BraceGroup(group) = body else {
        return None;
    };
    let CompoundListItem(and_or, _separator) = group.list.0.first()?;
    match and_or.first.seq.first()? {
        Command::Simple(command) => Some(command),
        Command::Compound(..) | Command::Function(_) => None,
    }
}

fn command_declarations<'program>(
    command: &'program SimpleCommand,
    parameter_types: Option<&[String]>,
    aliases: &Aliases,
) -> Vec<(&'program str, bool)> {
    let names = declared_names(command);
    if let Some(types) = parameter_types {
        let are_numbers = types.iter().map(|type_name| is_numeric(type_name, aliases));
        return names.into_iter().zip(are_numbers).collect();
    }
    let Some(command_name) = &command.word_or_name else {
        return Vec::new();
    };
    if command_name.value == "__lucash_declare" || command_name.value == "__lucash_type" {
        return lucash_declaration(command, aliases).into_iter().collect();
    }
    if DECLARATION_COMMANDS.contains(&command_name.value.as_str()) {
        return names.into_iter().map(|name| (name, false)).collect();
    }
    Vec::new()
}

fn declared_names(command: &SimpleCommand) -> Vec<&str> {
    suffix_items(command)
        .filter_map(|item| match item {
            CommandPrefixOrSuffixItem::AssignmentWord(assignment, _word) => {
                Some(assigned_name(assignment))
            }
            CommandPrefixOrSuffixItem::Word(word) if !word.value.starts_with('-') => {
                word.value.split('=').next()
            }
            CommandPrefixOrSuffixItem::Word(_)
            | CommandPrefixOrSuffixItem::IoRedirect(_)
            | CommandPrefixOrSuffixItem::ProcessSubstitution(..) => None,
        })
        .collect()
}

/// Returns the name of a `const` or `var` declaration, and whether its type
/// is `number`. The words are: keyword, name, type, expression.
fn lucash_declaration<'program>(
    command: &'program SimpleCommand,
    aliases: &Aliases,
) -> Option<(&'program str, bool)> {
    let mut words = suffix_items(command).filter_map(|item| match item {
        CommandPrefixOrSuffixItem::Word(word) => Some(word),
        CommandPrefixOrSuffixItem::AssignmentWord(..)
        | CommandPrefixOrSuffixItem::IoRedirect(_)
        | CommandPrefixOrSuffixItem::ProcessSubstitution(..) => None,
    });
    let _keyword = words.next()?;
    let name = words.next()?;
    let type_text = brush_parser::unquote_str(&words.next()?.value);
    Some((name.value.as_str(), is_numeric(&type_text, aliases)))
}

fn is_numeric(type_name: &str, aliases: &Aliases) -> bool {
    matches!(
        aliases.type_of(type_name),
        Some(Type::Number | Type::Integer)
    )
}

fn suffix_items(command: &SimpleCommand) -> impl Iterator<Item = &CommandPrefixOrSuffixItem> {
    command.suffix.iter().flat_map(|suffix| suffix.0.iter())
}
