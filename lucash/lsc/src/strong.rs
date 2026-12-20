//! The strong rules: each value has a known type, and each command is
//! known before the file runs.

use std::collections::BTreeSet;

use brush_parser::ast::{CommandPrefixOrSuffixItem, SimpleCommand, Word};

use crate::{Diagnostic, calls::Found, expansions, forms, strict::DECLARATION_COMMANDS};

/// The names whose type a strong rule needs to know.
pub struct Names<'program> {
    /// Each name that is only a number. Its expansion cannot split.
    pub numbers: BTreeSet<&'program str>,
    /// Each `block` parameter. Its expansion can be a command name.
    pub blocks: BTreeSet<&'program str>,
}

/// Returns the errors of the strong rules in a program.
pub fn check(file: &str, found: &Found<'_>, names: &Names<'_>) -> Vec<Diagnostic> {
    let numbers = &names.numbers;
    let commands = found
        .commands
        .iter()
        .flat_map(|command| command_errors(file, command, names));
    let loops = found
        .loops
        .iter()
        .flat_map(|clause| clause.values.iter().flatten())
        .flat_map(|word| {
            let mut errors = split_errors(file, word, numbers);
            errors.extend(indirect_errors(file, word));
            errors
        });
    let mut errors: Vec<Diagnostic> = commands.chain(loops).collect();
    errors.extend(forms::check(file, found, numbers));
    errors
}

fn command_errors(file: &str, command: &SimpleCommand, names: &Names<'_>) -> Vec<Diagnostic> {
    let numbers = &names.numbers;
    let mut errors: Vec<Diagnostic> = forbidden_command(file, command)
        .into_iter()
        .chain(dynamic_name(file, command, &names.blocks))
        .chain(nameref(file, command))
        .collect();
    errors.extend(split_positions(command).flat_map(|word| split_errors(file, word, numbers)));
    errors.extend(command_words(command).flat_map(|word| indirect_errors(file, word)));
    errors
}

/// Returns an error for a command name that comes from an expansion. The
/// expansion of a `block` parameter alone is allowed: the runtime checked
/// that it names a function.
fn dynamic_name(
    file: &str,
    command: &SimpleCommand,
    blocks: &BTreeSet<&str>,
) -> Option<Diagnostic> {
    let name = run_name(command)?;
    if !expansions::has_expansion(&name.value) || is_block(&name.value, blocks) {
        return None;
    }
    let message = format!(
        "the command name `{}` comes from an expansion; use a fixed name",
        name.value
    );
    at_word(file, name, message)
}

/// Returns an error for `declare -n`, `local -n`, or `typeset -n`, also in a
/// group of flags such as `-rn`. `export -n` removes the export flag, so it
/// is allowed.
fn nameref(file: &str, command: &SimpleCommand) -> Option<Diagnostic> {
    let name = command.word_or_name.as_ref()?;
    if !["declare", "local", "typeset"].contains(&name.value.as_str()) {
        return None;
    }
    let flags = command_words(command)
        .skip(1)
        .find(|word| word.value.starts_with('-') && word.value.contains('n'))?;
    let message = format!(
        "`{} {}` makes an indirect name; use a record",
        name.value, flags.value
    );
    at_word(file, flags, message)
}

/// Returns `true` if a word is only the expansion of a block parameter:
/// `"$x"`, `$x`, `"${x}"`, or `${x}`.
fn is_block(word: &str, blocks: &BTreeSet<&str>) -> bool {
    let unquoted = word
        .strip_prefix('"')
        .and_then(|text| text.strip_suffix('"'))
        .unwrap_or(word);
    let Some(expansion) = unquoted.strip_prefix('$') else {
        return false;
    };
    let name = expansion
        .strip_prefix('{')
        .and_then(|text| text.strip_suffix('}'))
        .unwrap_or(expansion);
    blocks.contains(name)
}

/// Returns the command name, then each word of the prefix and the suffix.
fn command_words(command: &SimpleCommand) -> impl Iterator<Item = &Word> {
    let prefix = command.prefix.iter().flat_map(|prefix| prefix.0.iter());
    let suffix = command.suffix.iter().flat_map(|suffix| suffix.0.iter());
    let words = prefix.chain(suffix).filter_map(|item| match item {
        CommandPrefixOrSuffixItem::Word(word)
        | CommandPrefixOrSuffixItem::AssignmentWord(_, word) => Some(word),
        CommandPrefixOrSuffixItem::IoRedirect(_)
        | CommandPrefixOrSuffixItem::ProcessSubstitution(..) => None,
    });
    command.word_or_name.iter().chain(words)
}

/// Returns an error for each indirect name in a word.
pub fn indirect_errors(file: &str, word: &Word) -> Vec<Diagnostic> {
    expansions::indirect(&word.value)
        .into_iter()
        .filter_map(|text| {
            at_word(
                file,
                word,
                format!("`{text}` is an indirect name; use a record"),
            )
        })
        .collect()
}

fn forbidden_command(file: &str, command: &SimpleCommand) -> Option<Diagnostic> {
    let name = run_name(command)?;
    let message = match name.value.as_str() {
        "eval" => "`eval` is not allowed in a strong file",
        "source" => "`source` is not allowed in a strong file; use import",
        "." => "`.` is not allowed in a strong file; use import",
        _ => return None,
    };
    at_word(file, name, message.to_owned())
}

/// Returns the word that names the command that runs. After `builtin` or
/// `command`, it is the first word that is not an option. `command -v` and
/// `command -V` only print what a name is, so they run no command.
fn run_name(command: &SimpleCommand) -> Option<&Word> {
    let arguments = command
        .suffix
        .iter()
        .flat_map(|suffix| suffix.0.iter())
        .filter_map(|item| match item {
            CommandPrefixOrSuffixItem::Word(word) => Some(word),
            CommandPrefixOrSuffixItem::AssignmentWord(..)
            | CommandPrefixOrSuffixItem::IoRedirect(_)
            | CommandPrefixOrSuffixItem::ProcessSubstitution(..) => None,
        });
    let mut words = command.word_or_name.iter().chain(arguments);
    let mut name = words.next()?;
    while name.value == "builtin" || name.value == "command" {
        let wrapper = name;
        name = words.next()?;
        while name.value.starts_with('-') {
            if wrapper.value == "command" && name.value.contains(['v', 'V']) {
                return None;
            }
            name = words.next()?;
        }
    }
    Some(name)
}

/// Returns each argument word that bash splits. An assignment word of a
/// declaration command, such as `local x=$y`, does not split.
fn split_positions(command: &SimpleCommand) -> impl Iterator<Item = &Word> {
    let declares = command
        .word_or_name
        .as_ref()
        .is_some_and(|name| DECLARATION_COMMANDS.contains(&name.value.as_str()));
    let items = command.suffix.iter().flat_map(|suffix| suffix.0.iter());
    items.filter_map(move |item| match item {
        CommandPrefixOrSuffixItem::Word(word) => Some(word),
        CommandPrefixOrSuffixItem::AssignmentWord(_assignment, word) => (!declares).then_some(word),
        CommandPrefixOrSuffixItem::IoRedirect(_)
        | CommandPrefixOrSuffixItem::ProcessSubstitution(..) => None,
    })
}

/// Returns an error for each expansion in a word that can split.
pub fn split_errors(file: &str, word: &Word, numbers: &BTreeSet<&str>) -> Vec<Diagnostic> {
    expansions::splitting(&word.value, numbers)
        .into_iter()
        .filter_map(|text| {
            let message = format!("`{text}` can split into words; put it in double quotes");
            at_word(file, word, message)
        })
        .collect()
}

/// Returns an error at the start of a word.
pub fn at_word(file: &str, word: &Word, message: String) -> Option<Diagnostic> {
    let start = &word.loc.as_ref()?.start;
    Some(Diagnostic::at(file, start.line, start.column, message))
}
