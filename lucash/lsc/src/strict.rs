//! The strict rules: each function and each new name needs a type.

use std::collections::BTreeSet;

use brush_parser::{
    SourceSpan,
    ast::{Assignment, AssignmentName, CommandPrefixOrSuffixItem, SimpleCommand},
};
use lucash_syntax::TypedFunction;

use crate::{Diagnostic, calls::Found, shell_variables::SHELL_VARIABLES};

/// The commands that declare names. Their assignment words do not split.
pub const DECLARATION_COMMANDS: [&str; 6] = [
    "__lucash_declare",
    "local",
    "declare",
    "typeset",
    "readonly",
    "export",
];

/// Returns the errors of the strict rules in a program.
/// `imported` holds the names that the imports of the script give it, or
/// `None` if lsc cannot see them.
pub fn check(
    script: &crate::Script<'_>,
    found: &Found<'_>,
    functions: &[TypedFunction],
    imported: Option<&crate::unset_names::Imported>,
) -> Vec<Diagnostic> {
    let file = script.name;
    let mut diagnostics = untyped_functions(file, found, functions);
    let names = imported.map(|imported| &imported.names);
    diagnostics.extend(new_names(file, found, names));
    diagnostics.extend(untyped_declarations(file, found, functions));
    diagnostics.extend(crate::strict_positionals::positional_errors(
        file, found, functions,
    ));
    diagnostics.extend(crate::strict_reads::environment_errors(script, found));
    diagnostics
}

/// The declaration commands that need a type in a strict file. `readonly`
/// gives a constant, and `export` gives an environment variable.
const TYPED_COMMANDS: [&str; 3] = ["local", "declare", "typeset"];

/// The flags that give a declared name a type, or that make a name without
/// a value of its own: `-i` a number, `-a` and `-A` arrays, `-r` a
/// constant, `-n` an indirect name, and `-x` an environment variable.
const TYPE_FLAGS: [char; 6] = ['i', 'a', 'A', 'r', 'n', 'x'];

/// Returns an error for each name of `local`, `declare`, or `typeset`
/// without a type. A shell variable has a type already, and the `local`
/// that binds the parameters of a typed function has their types.
fn untyped_declarations(
    file: &str,
    found: &Found<'_>,
    functions: &[TypedFunction],
) -> Vec<Diagnostic> {
    let typed = crate::typed_names::typed_names(found);
    let bindings = crate::numbers::parameter_bindings(found, functions);
    found
        .commands
        .iter()
        .filter(|command| {
            !bindings
                .iter()
                .any(|(binding, _types)| std::ptr::eq(*binding, **command))
        })
        .filter_map(|command| {
            let keyword = command.word_or_name.as_ref()?;
            let needs_type = TYPED_COMMANDS.contains(&keyword.value.as_str());
            (needs_type && !has_type_flag(command)).then_some((keyword.value.as_str(), command))
        })
        .flat_map(|(keyword, command)| {
            declared_words(command)
                .into_iter()
                .filter(|(name, span)| {
                    !SHELL_VARIABLES.contains(name)
                        && !crate::typed_names::is_typed_on(&typed, name, span.start.line)
                })
                .map(move |(name, span)| {
                    let message = format!(
                        "`{name}` has no declared type; add one, as in `{keyword} {name}: string`"
                    );
                    at(file, span, message)
                })
        })
        .collect()
}

fn has_type_flag(command: &SimpleCommand) -> bool {
    command
        .suffix
        .iter()
        .flat_map(|suffix| suffix.0.iter())
        .any(|item| {
            matches!(item, CommandPrefixOrSuffixItem::Word(word)
            if word.value.starts_with('-') && word.value.contains(TYPE_FLAGS))
        })
}

/// Returns each name that a declaration command declares, with its place.
fn declared_words(command: &SimpleCommand) -> Vec<(&str, &SourceSpan)> {
    command
        .suffix
        .iter()
        .flat_map(|suffix| suffix.0.iter())
        .filter_map(|item| match item {
            CommandPrefixOrSuffixItem::AssignmentWord(assignment, _word) => {
                Some((assigned_name(assignment), &assignment.loc))
            }
            CommandPrefixOrSuffixItem::Word(word) if !word.value.starts_with('-') => {
                Some((word.value.as_str(), word.loc.as_ref()?))
            }
            CommandPrefixOrSuffixItem::Word(_)
            | CommandPrefixOrSuffixItem::IoRedirect(_)
            | CommandPrefixOrSuffixItem::ProcessSubstitution(..) => None,
        })
        .collect()
}

fn untyped_functions(
    file: &str,
    found: &Found<'_>,
    functions: &[TypedFunction],
) -> Vec<Diagnostic> {
    found
        .functions
        .iter()
        .map(|definition| &definition.fname)
        .filter(|name| !crate::generated::is_block(&name.value))
        .filter(|name| crate::generated::typed_function(functions, &name.value).is_none())
        .filter_map(|name| {
            let message = format!("function `{}` has no typed signature", name.value);
            Some(at(file, name.loc.as_ref()?, message))
        })
        .collect()
}

/// Returns an error for each assignment to a new name. A name that the
/// file declares, a shell variable, and a name that an imported module sets
/// are not new. If lsc cannot see the names of a module (`imported` is
/// `None`), each name that the file does not declare is new, as for a file
/// without imports.
fn new_names(
    file: &str,
    found: &Found<'_>,
    imported: Option<&BTreeSet<String>>,
) -> Vec<Diagnostic> {
    let mut known = declared_names(found);
    known.extend(SHELL_VARIABLES);
    known.extend(imported.into_iter().flatten().map(String::as_str));
    let statements = found
        .commands
        .iter()
        .filter(|command| command.word_or_name.is_none());
    let mut diagnostics = Vec::new();
    for assignment in statements.flat_map(|command| assignments(command)) {
        let name = assigned_name(assignment);
        if known.insert(name) {
            let message = format!("`{name}` has no declared type; declare it with var or const");
            diagnostics.push(at(file, &assignment.loc, message));
        }
    }
    diagnostics
}

pub fn declared_names<'program>(found: &Found<'program>) -> BTreeSet<&'program str> {
    let declarations = found.commands.iter().filter(|command| {
        command
            .word_or_name
            .as_ref()
            .is_some_and(|name| DECLARATION_COMMANDS.contains(&name.value.as_str()))
    });
    let typed = found
        .commands
        .iter()
        .filter(|command| crate::strict_positionals::is_type_call(command))
        .filter_map(|command| crate::arguments(command).nth(1))
        .map(|word| word.value.as_str());
    declarations
        .flat_map(|command| command.suffix.iter().flat_map(|suffix| suffix.0.iter()))
        .filter_map(|item| match item {
            CommandPrefixOrSuffixItem::AssignmentWord(assignment, _word) => {
                Some(assigned_name(assignment))
            }
            CommandPrefixOrSuffixItem::Word(word) => word.value.split('=').next(),
            CommandPrefixOrSuffixItem::IoRedirect(_)
            | CommandPrefixOrSuffixItem::ProcessSubstitution(..) => None,
        })
        .chain(typed)
        .collect()
}

pub fn assignments(command: &SimpleCommand) -> impl Iterator<Item = &Assignment> {
    command.prefix.iter().flat_map(|prefix| {
        prefix.0.iter().filter_map(|item| match item {
            CommandPrefixOrSuffixItem::AssignmentWord(assignment, _word) => Some(assignment),
            CommandPrefixOrSuffixItem::Word(_)
            | CommandPrefixOrSuffixItem::IoRedirect(_)
            | CommandPrefixOrSuffixItem::ProcessSubstitution(..) => None,
        })
    })
}

/// Returns the name that an assignment sets.
pub fn assigned_name(assignment: &Assignment) -> &str {
    let name = raw_assigned_name(assignment);
    name.strip_prefix(lucash_syntax::VALUE_PREFIX)
        .unwrap_or(name)
}

pub const fn raw_assigned_name(assignment: &Assignment) -> &str {
    match &assignment.name {
        AssignmentName::VariableName(name) | AssignmentName::ArrayElementName(name, _) => {
            name.as_str()
        }
    }
}

fn at(file: &str, span: &SourceSpan, message: String) -> Diagnostic {
    Diagnostic::at(file, span.start.line, span.start.column, message)
}
