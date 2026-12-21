//! The names that commands, loops, and tests set or declare: assignments,
//! declaration commands, the commands that read input, `let`, `for`, and
//! `-v` tests.

use brush_parser::ast::{
    CommandPrefixOrSuffixItem, ExtendedTestExpr, SimpleCommand, UnaryPredicate, Word,
};

use super::{
    arithmetic_uses::arithmetic_uses,
    name_uses::{Place, Uses},
    word_uses::{TextKind, text_uses},
};
use crate::{
    calls::Found, strict::assigned_name, strict_reads::is_environment_name, words::call_arguments,
};

/// The commands that declare the names of their arguments.
const DECLARATIONS: [&str; 5] = ["local", "declare", "typeset", "readonly", "export"];

/// The commands that set each name in their arguments.
const INPUT_COMMANDS: [&str; 3] = ["read", "mapfile", "readarray"];

/// Adds the names that the commands, the loops, and the tests of a program
/// set, and the reads in the arguments of `let`.
pub fn collect(found: &Found<'_>, origin: Place, uses: &mut Uses) {
    for command in &found.commands {
        command_sets(command, origin, uses);
    }
    for clause in &found.loops {
        uses.set(&clause.variable_name);
    }
    for test in &found.tests {
        test_sets(&test.expr, uses);
    }
}

fn command_sets(command: &SimpleCommand, origin: Place, uses: &mut Uses) {
    for item in command.prefix.iter().flat_map(|prefix| prefix.0.iter()) {
        if let CommandPrefixOrSuffixItem::AssignmentWord(assignment, _word) = item {
            uses.set(assigned_name(assignment));
        }
    }
    let Some(command_name) = command.word_or_name.as_ref() else {
        return;
    };
    if command_name.value == "__lucash_type" {
        typed_inputs(command, uses);
    }
    let arguments: Vec<&Word> = call_arguments(command).flatten().collect();
    let words = arguments.iter().map(|word| word.value.as_str());
    let names: Vec<&str> = match command_name.value.as_str() {
        keyword if DECLARATIONS.contains(&keyword) => declared(command),
        "__lucash_declare" | "__lucash_type" => words.skip(1).take(1).collect(),
        keyword if INPUT_COMMANDS.contains(&keyword) => words.collect(),
        "printf" | "[" | "test" => after_flag(words, "-v"),
        "getopts" => words.skip(1).take(1).collect(),
        "let" => {
            let_uses(&arguments, origin, uses);
            Vec::new()
        }
        _ => Vec::new(),
    };
    for name in names {
        set_identifier(name, uses);
    }
}

/// Declares each environment variable that the value of a typed
/// declaration reads, such as `NO_COLOR` in
/// `local no_color: string = "$NO_COLOR"`. The strict rule asks for this
/// typed read of an environment variable, and it marks the variable as an
/// input of the file. The value is the prefix assignment of
/// `__lucash_type`.
fn typed_inputs(command: &SimpleCommand, uses: &mut Uses) {
    let mut value = Uses::default();
    for item in command.prefix.iter().flat_map(|prefix| prefix.0.iter()) {
        if let CommandPrefixOrSuffixItem::AssignmentWord(_assignment, word) = item {
            text_uses(&word.value, Place::START, TextKind::Word, &mut value);
        }
    }
    for read in value.reads {
        if is_environment_name(&read.name) {
            uses.set(&read.name);
        }
    }
}

/// Returns each name that a declaration command declares, with or without
/// a value: `local -a files` declares `files`.
fn declared(command: &SimpleCommand) -> Vec<&str> {
    command
        .suffix
        .iter()
        .flat_map(|suffix| suffix.0.iter())
        .filter_map(|item| match item {
            CommandPrefixOrSuffixItem::AssignmentWord(assignment, _word) => {
                Some(assigned_name(assignment))
            }
            CommandPrefixOrSuffixItem::Word(word) if !word.value.starts_with(['-', '+']) => {
                Some(word.value.as_str())
            }
            CommandPrefixOrSuffixItem::Word(_)
            | CommandPrefixOrSuffixItem::IoRedirect(_)
            | CommandPrefixOrSuffixItem::ProcessSubstitution(..) => None,
        })
        .collect()
}

/// Returns the word after each `flag`, such as the name in `printf -v name`.
fn after_flag<'word>(words: impl Iterator<Item = &'word str>, flag: &str) -> Vec<&'word str> {
    let words: Vec<&str> = words.collect();
    words
        .windows(2)
        .filter_map(|pair| match pair {
            [first, second] if *first == flag => Some(*second),
            _ => None,
        })
        .collect()
}

/// Adds the uses of each argument of `let`, which bash reads as arithmetic.
fn let_uses(arguments: &[&Word], origin: Place, uses: &mut Uses) {
    for word in arguments {
        let Some(span) = &word.loc else {
            continue;
        };
        let text = brush_parser::unquote_str(&word.value);
        arithmetic_uses(&text, origin.inner(&span.start), uses);
    }
}

/// Adds the names that `[[ -v name ]]` declares.
fn test_sets(expression: &ExtendedTestExpr, uses: &mut Uses) {
    match expression {
        ExtendedTestExpr::And(left, right) | ExtendedTestExpr::Or(left, right) => {
            test_sets(left, uses);
            test_sets(right, uses);
        }
        ExtendedTestExpr::Not(inner) | ExtendedTestExpr::Parenthesized(inner) => {
            test_sets(inner, uses);
        }
        ExtendedTestExpr::UnaryTest(UnaryPredicate::ShellVariableIsSetAndAssigned, word) => {
            set_identifier(&word.value, uses);
        }
        ExtendedTestExpr::UnaryTest(..) | ExtendedTestExpr::BinaryTest(..) => {}
    }
}

/// Sets the name at the start of a word, such as `name` in `name`,
/// `"name"`, `name=value`, or `name[0]`. A word that does not start with a
/// name sets nothing.
fn set_identifier(word: &str, uses: &mut Uses) {
    let text = brush_parser::unquote_str(word);
    let end = text
        .find(|character: char| character != '_' && !character.is_ascii_alphanumeric())
        .unwrap_or(text.len());
    let name = text.get(..end).unwrap_or_default();
    if name.starts_with(|character: char| character == '_' || character.is_ascii_alphabetic()) {
        uses.set(name);
    }
}
