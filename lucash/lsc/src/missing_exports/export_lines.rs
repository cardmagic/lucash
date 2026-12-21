//! The export lines of a module, by where they run: at the top level, in a
//! function body, or in a branch, a loop, or a group at the top level.

use std::collections::BTreeSet;

use brush_parser::ast::{Command, FunctionDefinition, Program, SeparatorOperator, SimpleCommand};

use crate::{
    calls::{self, Found},
    words,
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

/// Returns the export lines of a module. Returns `None` if an export line
/// is in a branch, a loop, or a group at the top level, because the run
/// decides if that line runs.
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
        let Some(name) = export_name(command) else {
            continue;
        };
        if top.iter().any(|line| std::ptr::eq(*line, *command)) {
            lines.top.insert(name);
            continue;
        }
        let enclosing = enclosing_functions(&bodies, command);
        if enclosing.is_empty() {
            return None;
        }
        if enclosing.iter().any(|function| can_call(source, function)) {
            lines.called.insert(name);
        }
    }
    Some(lines)
}

/// Returns the name of an `export` line: `__lucash_export NAME`.
fn export_name(command: &SimpleCommand) -> Option<String> {
    let (name, mut arguments) = words::invocation(command)?;
    if name.value != "__lucash_export" {
        return None;
    }
    arguments
        .next()
        .map(|word| brush_parser::unquote_str(&word.value))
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

/// Returns `true` if the text of the module has the name of a function
/// more than once: in its definition, and in a call, a trap, or another
/// word. A function whose name is only in its definition cannot run when
/// the module loads.
fn can_call(source: &str, name: &str) -> bool {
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
