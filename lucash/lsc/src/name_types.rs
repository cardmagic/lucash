//! The types of the names of a program, from their declarations (section
//! 2.3 of the spec). A name has a type only if each of its declarations in
//! the file gives that same type.

use std::collections::{BTreeMap, BTreeSet};

use brush_parser::ast::{AssignmentValue, CommandPrefixOrSuffixItem, SimpleCommand};
use lucash_syntax::{
    TypedFunction,
    types::{Literal, Type},
};

use crate::{
    aliases::Aliases,
    calls::Found,
    numbers::parameter_bindings,
    strict::{DECLARATION_COMMANDS, assigned_name},
    typed_names::{TypedName, is_typed_on, typed_names},
};

/// The type of each name whose declarations agree, and each name with
/// more than one declaration.
#[derive(Default)]
pub struct NameTypes {
    types: BTreeMap<String, Type>,
    repeated: BTreeSet<String>,
}

impl NameTypes {
    /// Returns the type of a name, if lsc knows it.
    pub fn get(&self, name: &str) -> Option<&Type> {
        self.types.get(name)
    }

    /// Returns `true` if the program declares the name more than once.
    pub fn is_repeated(&self, name: &str) -> bool {
        self.repeated.contains(name)
    }
}

/// Returns the types of the names of a program.
pub fn collect(found: &Found<'_>, functions: &[TypedFunction], aliases: &Aliases) -> NameTypes {
    let mut declared: Vec<(&str, Option<Type>)> = Vec::new();
    let bindings = parameter_bindings(found, functions);
    for (binding, types) in &bindings {
        let names = plain_types(binding).into_iter().map(|(name, _type)| name);
        declared.extend(names.zip(types.iter()).map(|(name, type_text)| {
            let element = type_text.strip_prefix("...").unwrap_or(type_text);
            (name, aliases.type_of(element))
        }));
    }
    let typed = typed_names(found);
    for command in &found.commands {
        if !bindings
            .iter()
            .any(|(binding, _types)| std::ptr::eq(*binding, *command))
        {
            declared.extend(command_types(command, &typed, aliases));
        }
    }
    let loops = found.loops.iter();
    declared.extend(loops.map(|clause| (clause.variable_name.as_str(), Some(Type::String))));
    let mut grouped: BTreeMap<&str, Vec<Option<Type>>> = BTreeMap::new();
    for (name, found_type) in declared {
        grouped.entry(name).or_default().push(found_type);
    }
    let repeated = grouped
        .iter()
        .filter(|(_name, found_types)| found_types.len() > 1)
        .map(|(name, _found_types)| (*name).to_owned())
        .collect();
    NameTypes {
        types: grouped
            .into_iter()
            .filter_map(|(name, found_types)| Some((name.to_owned(), agreed(&found_types)?)))
            .collect(),
        repeated,
    }
}

fn agreed(types: &[Option<Type>]) -> Option<Type> {
    let first = types.first()?.as_ref()?;
    types
        .iter()
        .all(|other| other.as_ref() == Some(first))
        .then(|| first.clone())
}

/// Returns each name that a command declares, with the type that the
/// declaration gives it, or `None` for a declaration without a type.
fn command_types<'program>(
    command: &'program SimpleCommand,
    typed: &[TypedName<'program>],
    aliases: &Aliases,
) -> Vec<(&'program str, Option<Type>)> {
    let Some(command_name) = &command.word_or_name else {
        return Vec::new();
    };
    let name = command_name.value.as_str();
    if name == "__lucash_type" || name == "__lucash_declare" {
        let mut words = crate::arguments(command).skip(1);
        let (Some(declared), Some(type_word)) = (words.next(), words.next()) else {
            return Vec::new();
        };
        let type_text = brush_parser::unquote_str(&type_word.value);
        let found_type = (!type_text.is_empty())
            .then(|| aliases.type_of(&type_text))
            .flatten();
        return vec![(declared.value.as_str(), found_type)];
    }
    if !DECLARATION_COMMANDS.contains(&name) {
        return Vec::new();
    }
    let line = command_name.loc.as_ref().map_or(0, |span| span.start.line);
    plain_types(command)
        .into_iter()
        .filter(|(declared, _type)| !is_typed_on(typed, declared, line))
        .collect()
}

/// Returns each name of a plain declaration command, with the type of its
/// flags: `-i` is a number, `-a` is `string[]`, and `-A` is
/// `Record<string, string>`. A constant with a literal value has the
/// literal type of the value.
fn plain_types(command: &SimpleCommand) -> Vec<(&str, Option<Type>)> {
    let items: Vec<&CommandPrefixOrSuffixItem> = command
        .suffix
        .iter()
        .flat_map(|suffix| suffix.0.iter())
        .collect();
    let flags: String = items
        .iter()
        .filter_map(|item| match item {
            CommandPrefixOrSuffixItem::Word(word) => word.value.strip_prefix('-'),
            CommandPrefixOrSuffixItem::AssignmentWord(..)
            | CommandPrefixOrSuffixItem::IoRedirect(_)
            | CommandPrefixOrSuffixItem::ProcessSubstitution(..) => None,
        })
        .collect();
    let constant = flags.contains('r')
        || command
            .word_or_name
            .as_ref()
            .is_some_and(|name| name.value == "readonly");
    items
        .into_iter()
        .filter_map(|item| match item {
            CommandPrefixOrSuffixItem::AssignmentWord(assignment, _word) => {
                let literal = constant.then(|| literal_value(&assignment.value)).flatten();
                Some((assigned_name(assignment), flag_type(&flags).or(literal)))
            }
            CommandPrefixOrSuffixItem::Word(word) if !word.value.starts_with('-') => {
                Some((word.value.split('=').next()?, flag_type(&flags)))
            }
            CommandPrefixOrSuffixItem::Word(_)
            | CommandPrefixOrSuffixItem::IoRedirect(_)
            | CommandPrefixOrSuffixItem::ProcessSubstitution(..) => None,
        })
        .collect()
}

fn flag_type(flags: &str) -> Option<Type> {
    if flags.contains('i') {
        return Some(Type::Number);
    }
    if flags.contains('A') {
        return Some(Type::Record(Box::new(Type::String), Box::new(Type::String)));
    }
    flags
        .contains('a')
        .then(|| Type::Array(Box::new(Type::String)))
}

fn literal_value(value: &AssignmentValue) -> Option<Type> {
    let AssignmentValue::Scalar(word) = value else {
        return None;
    };
    (!word.value.contains(['$', '`']))
        .then(|| Type::Literal(Literal::Text(brush_parser::unquote_str(&word.value))))
}
