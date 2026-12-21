//! The export lines of a module, by where they run: at the top level, in a
//! function body, or in a branch, a loop, or a group at the top level.

use std::collections::BTreeSet;

use brush_parser::ast::{Command, FunctionDefinition, Program, SeparatorOperator, SimpleCommand};

use crate::{
    calls::{self, Found},
    expansions, words,
};

/// The names of the export lines of a module that can run when the module
/// loads.
pub struct ExportLines {
    /// The names of the export lines at the top level. They run once when
    /// the module loads.
    pub top: BTreeSet<String>,
    /// The names of the export lines in the body of a function that the
    /// module can call when it loads.
    pub called: BTreeSet<String>,
}

/// One `__lucash_export` command that can export a name.
enum Line {
    /// The command exports this name.
    Name(String),
    /// The command has an argument that `lsc` cannot read as fixed text,
    /// such as `"$name"`, so the run decides its name or its count of
    /// arguments.
    Unknown,
}

/// Returns the export lines of a module. Returns `None` if an export line
/// is in a branch, a loop, or a group at the top level, because the run
/// decides if that line runs. Returns `None` also for an export line with
/// an argument that is not fixed text.
pub fn read(program: &Program, found: &Found<'_>, source: &str) -> Option<ExportLines> {
    let top = load_commands(program);
    let bodies: Vec<_> = found
        .functions
        .iter()
        .map(|definition| (*definition, calls::walk_function(definition)))
        .collect();
    let mut lines = ExportLines {
        top: BTreeSet::new(),
        called: BTreeSet::new(),
    };
    for command in &found.commands {
        let name = match export_line(command) {
            None => continue,
            Some(Line::Unknown) => return None,
            Some(Line::Name(name)) => name,
        };
        if top.iter().any(|line| std::ptr::eq(*line, *command)) {
            lines.top.insert(name);
            continue;
        }
        let enclosing = enclosing_functions(&bodies, command);
        if enclosing.is_empty() {
            return None;
        }
        if enclosing
            .iter()
            .any(|function| can_call(source, found, function))
        {
            lines.called.insert(name);
        }
    }
    Some(lines)
}

/// Returns the export line of a command, `__lucash_export NAME`, or
/// `None` for another command. Bash removes the quotes of the command
/// name, so `"__lucash_export"` is an export line too. The runtime refuses
/// `__lucash_export` with no name or with two or more names, and exports
/// nothing, so such a command is not an export line. A process
/// substitution is an argument that is not fixed text.
fn export_line(command: &SimpleCommand) -> Option<Line> {
    let (command_name, arguments) = words::invocation(command)?;
    if brush_parser::unquote_str(&command_name.value) != "__lucash_export" {
        return None;
    }
    if words::call_arguments(command).any(|argument| argument.is_none()) {
        return Some(Line::Unknown);
    }
    let names: Option<Vec<String>> = arguments.map(|word| fixed_name(&word.value)).collect();
    match names.as_deref() {
        None => Some(Line::Unknown),
        Some([name]) => Some(Line::Name(name.clone())),
        Some(_) => None,
    }
}

/// Returns the name in a word if the word is fixed text: no expansion, and
/// only the characters of a name after bash removes the quotes. A glob or a
/// brace expansion is not fixed text.
fn fixed_name(word: &str) -> Option<String> {
    if expansions::has_expansion(word) {
        return None;
    }
    let name = brush_parser::unquote_str(word);
    let is_name = !name.is_empty()
        && name.chars().all(|character| {
            character == '_' || character == '-' || character.is_ascii_alphanumeric()
        });
    is_name.then_some(name)
}

/// Returns each simple command that runs once when the module loads: the
/// first command of a list item at the top level, not in the background.
fn load_commands(program: &Program) -> Vec<&SimpleCommand> {
    program
        .complete_commands
        .iter()
        .flat_map(|list| list.0.iter())
        .filter(|item| !matches!(item.1, SeparatorOperator::Async))
        .filter_map(|item| match item.0.first.seq.as_slice() {
            [Command::Simple(command)] => Some(command),
            _ => None,
        })
        .collect()
}

/// Returns the name of each function whose body holds the command.
fn enclosing_functions<'program>(
    bodies: &[(&'program FunctionDefinition, Found<'program>)],
    command: &SimpleCommand,
) -> Vec<&'program str> {
    bodies
        .iter()
        .filter(|(_definition, body)| {
            body.commands
                .iter()
                .any(|inner| std::ptr::eq(*inner, command))
        })
        .map(|(definition, _body)| definition.fname.value.as_str())
        .collect()
}

/// Returns `true` if the module can call a function: a command name of the
/// module gives the name of the function after bash removes the quotes,
/// or the text of the module has the name in a place other than the
/// definition, such as a `trap`, a string, or a comment.
fn can_call(source: &str, found: &Found<'_>, name: &str) -> bool {
    let calls = found.commands.iter().any(|command| {
        words::invocation(command)
            .is_some_and(|(called, _arguments)| brush_parser::unquote_str(&called.value) == name)
    });
    calls || named_twice(source, name)
}

/// Returns `true` if the text of the module has the name of a function
/// more than once: in its definition and in one other place.
fn named_twice(source: &str, name: &str) -> bool {
    let is_name =
        |character: char| character == '_' || character == '-' || character.is_alphanumeric();
    source
        .match_indices(name)
        .filter(|(index, _text)| {
            let before = source
                .get(..*index)
                .and_then(|head| head.chars().next_back());
            let after = source
                .get(index + name.len()..)
                .and_then(|tail| tail.chars().next());
            !before.is_some_and(is_name) && !after.is_some_and(is_name)
        })
        .nth(1)
        .is_some()
}
