//! The names that hold only numbers.

use std::collections::{BTreeMap, BTreeSet};

use brush_parser::ast::{
    Command, CommandPrefixOrSuffixItem, CompoundCommand, CompoundListItem, SimpleCommand,
};
use lucash_syntax::TypedFunction;

use crate::{
    calls::Found,
    strict::{DECLARATION_COMMANDS, assigned_name},
};

/// Returns each name that the program declares only with the type `number`.
/// A name with one other declaration anywhere in the file is not a number.
pub fn number_names<'program>(
    found: &Found<'program>,
    functions: &[TypedFunction],
) -> BTreeSet<&'program str> {
    let mut only_numbers: BTreeMap<&str, bool> = BTreeMap::new();
    for (name, is_number) in declarations(found, functions) {
        let entry = only_numbers.entry(name).or_insert(true);
        *entry = *entry && is_number;
    }
    only_numbers
        .into_iter()
        .filter_map(|(name, is_number)| is_number.then_some(name))
        .collect()
}

fn declarations<'program>(
    found: &Found<'program>,
    functions: &[TypedFunction],
) -> Vec<(&'program str, bool)> {
    let bindings = parameter_bindings(found, functions);
    let commands = found.commands.iter().flat_map(|command| {
        let parameter_types = bindings
            .iter()
            .find(|(binding, _types)| std::ptr::eq(*binding, *command))
            .map(|(_binding, types)| *types);
        command_declarations(command, parameter_types)
    });
    let loops = found
        .loops
        .iter()
        .map(|clause| (clause.variable_name.as_str(), false));
    commands.chain(loops).collect()
}

/// Returns the `local` command that binds the parameters of each typed
/// function, with the types of the parameters.
fn parameter_bindings<'program, 'functions>(
    found: &Found<'program>,
    functions: &'functions [TypedFunction],
) -> Vec<(&'program SimpleCommand, &'functions [String])> {
    found
        .functions
        .iter()
        .filter_map(|definition| {
            let function = functions
                .iter()
                .find(|function| function.name == definition.fname.value)?;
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
) -> Vec<(&'program str, bool)> {
    let names = declared_names(command);
    if let Some(types) = parameter_types {
        let are_numbers = types.iter().map(|type_name| type_name == "number");
        return names.into_iter().zip(are_numbers).collect();
    }
    let Some(command_name) = &command.word_or_name else {
        return Vec::new();
    };
    if command_name.value == "__lucash_declare" {
        return lucash_declaration(command).into_iter().collect();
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
fn lucash_declaration(command: &SimpleCommand) -> Option<(&str, bool)> {
    let mut words = suffix_items(command).filter_map(|item| match item {
        CommandPrefixOrSuffixItem::Word(word) => Some(word),
        CommandPrefixOrSuffixItem::AssignmentWord(..)
        | CommandPrefixOrSuffixItem::IoRedirect(_)
        | CommandPrefixOrSuffixItem::ProcessSubstitution(..) => None,
    });
    let _keyword = words.next()?;
    let name = words.next()?;
    let type_text = brush_parser::unquote_str(&words.next()?.value);
    Some((name.value.as_str(), type_text == "number"))
}

fn suffix_items(command: &SimpleCommand) -> impl Iterator<Item = &CommandPrefixOrSuffixItem> {
    command.suffix.iter().flat_map(|suffix| suffix.0.iter())
}
