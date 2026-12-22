//! The names that commands, loops, and tests set or declare: assignments,
//! declaration commands, the commands that read input, `let`, `for`, and
//! `-v` tests.

use brush_parser::ast::{
    CommandPrefixOrSuffixItem, ExtendedTestExpr, SimpleCommand, UnaryPredicate, Word,
};

use super::{
    arithmetic_uses::arithmetic_uses,
    input_commands::input_names,
    name_uses::{Place, Uses},
    word_uses::{TextKind, text_uses},
};
use crate::{calls::Found, strict::assigned_name, strict_reads::is_environment_name};

/// The commands that declare the names of their arguments.
const DECLARATIONS: [&str; 5] = ["local", "declare", "typeset", "readonly", "export"];

/// The flags that make a declaration command print or find names, not
/// declare them: `-p` prints, and `-f` and `-F` name functions.
const QUERY_FLAGS: [char; 3] = ['p', 'f', 'F'];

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

/// Adds the names that a command sets. An assignment sets its name only in
/// a statement with no command, such as `count=1`. Before a command, as in
/// `count=1 env`, it sets the name only for that command.
fn command_sets(command: &SimpleCommand, origin: Place, uses: &mut Uses) {
    if command.word_or_name.is_none() {
        statement_sets(command, uses);
        return;
    }
    let Some((invoked, arguments)) = crate::words::invocation(command) else {
        return;
    };
    let command_name = brush_parser::unquote_str(&invoked.value);
    if command_name == "__lucash_type" {
        typed_inputs(command, uses);
    }
    let arguments: Vec<&Word> = arguments.collect();
    let unquoted: Vec<String> = arguments
        .iter()
        .map(|word| brush_parser::unquote_str(&word.value))
        .collect();
    if let Some(names) = input_names(&command_name, &unquoted) {
        for target in &names {
            set_target(target, uses);
        }
        return;
    }
    let targets = other_targets(
        &command_name,
        command,
        (&arguments, &unquoted),
        (origin, uses),
    );
    for target in targets {
        set_target(target, uses);
    }
}

/// Returns the targets of a command that is not a command of input, and
/// adds the uses of `let` and of `-v` tests.
fn other_targets<'command>(
    command_name: &str,
    command: &'command SimpleCommand,
    (arguments, unquoted): (&[&Word], &'command [String]),
    (origin, uses): (Place, &mut Uses),
) -> Vec<&'command str> {
    let words = unquoted.iter().map(String::as_str);
    match command_name {
        keyword if DECLARATIONS.contains(&keyword) => declared(command),
        "__lucash_declare" | "__lucash_type" | "getopts" => words.skip(1).take(1).collect(),
        "[" | "test" => {
            for tested in after_flag(words, "-v") {
                set_identifier(tested, uses);
            }
            Vec::new()
        }
        "let" => {
            let_uses(arguments, origin, uses);
            Vec::new()
        }
        _ => Vec::new(),
    }
}

/// Adds the names of the assignments of a statement with no command.
fn statement_sets(command: &SimpleCommand, uses: &mut Uses) {
    for item in command.prefix.iter().flat_map(|prefix| prefix.0.iter()) {
        if let CommandPrefixOrSuffixItem::AssignmentWord(assignment, _word) = item {
            uses.set(assigned_name(assignment));
        }
    }
}

/// Declares each environment variable that the value of a typed
/// declaration reads, such as `NO_COLOR` in
/// `local no_color: string = "$NO_COLOR"`. The strict rule asks for this
/// typed read of an environment variable, and it marks the variable as an
/// input of the file. The value is the prefix assignment of
/// `__lucash_type`.
fn typed_inputs(command: &SimpleCommand, uses: &mut Uses) {
    let mut value = Uses::with(uses.pipeline);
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
/// a value: `local -a files` declares `files`. A query, such as
/// `declare -p name` or `export -f name`, declares no name.
fn declared(command: &SimpleCommand) -> Vec<&str> {
    let items = || command.suffix.iter().flat_map(|suffix| suffix.0.iter());
    let queries = items().any(|item| {
        matches!(item, CommandPrefixOrSuffixItem::Word(word)
            if word.value.starts_with(['-', '+']) && word.value.contains(QUERY_FLAGS))
    });
    if queries {
        return Vec::new();
    }
    items()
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

/// Sets the name that a command sets, such as `name` in `read name` or
/// `name[0]` in `read "name[0]"`. A name that an expansion builds, such as
/// `"$target"`, is chosen at runtime, so it makes the uses unreadable.
fn set_target(word: &str, uses: &mut Uses) {
    let text = brush_parser::unquote_str(word);
    let end = text
        .find(|character: char| character != '_' && !character.is_ascii_alphanumeric())
        .unwrap_or(text.len());
    let rest = text.get(end..).unwrap_or_default();
    let named = end > 0 && (rest.is_empty() || rest.starts_with(['[', '=', '+']));
    if !named && text.contains(['$', '`']) {
        uses.unreadable = true;
        return;
    }
    set_identifier(word, uses);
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
