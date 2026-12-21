//! The names of an import: the runtime stops at an import that lists a name
//! that the module does not export, so `lsc` reports each such name first.

use std::collections::BTreeSet;

use brush_parser::ast::SimpleCommand;
use lucash_syntax::{BLOCK_PREFIX, contract::BODY_PREFIX, exports::missing_export};

use crate::{
    Diagnostic, Script,
    calls::{self, Found},
    commands::is_declaration_file,
    expansions,
    modules::{Import, imports},
    numbers, strong, words,
};

mod export_lines;

/// Returns an error for each name that an import lists and its module does
/// not export. A module that `lsc` cannot read or parse gives no error here.
pub fn check(script: &Script<'_>, found: &Found<'_>) -> Vec<Diagnostic> {
    imports(found)
        .iter()
        .flat_map(|import| missing(script, import))
        .collect()
}

fn missing(script: &Script<'_>, import: &Import<'_>) -> Vec<Diagnostic> {
    let Some(line) = import.word.loc.as_ref().map(|location| location.start.line) else {
        return Vec::new();
    };
    let text = script
        .source
        .lines()
        .nth(line.saturating_sub(1))
        .unwrap_or_default();
    let listed = listed_names(text);
    if listed.is_empty() {
        return Vec::new();
    }
    let Some(exported) = module_exports(script, import) else {
        return Vec::new();
    };
    listed
        .into_iter()
        .filter(|(name, _column)| !exported.contains(*name))
        .map(|(name, column)| {
            let message = missing_export(&import.specifier, name);
            Diagnostic::at(script.name, line, column, message)
        })
        .collect()
}

/// Returns each name that an `import { … } from "…"` line lists, as the
/// module exports it, with its column. Other lines list no name.
fn listed_names(line: &str) -> Vec<(&str, usize)> {
    let Some((head, _path)) = line.rsplit_once(" from ") else {
        return Vec::new();
    };
    let (Some(open), Some(close)) = (head.find('{'), head.rfind('}')) else {
        return Vec::new();
    };
    let mut names = Vec::new();
    let mut offset = open + 1;
    for entry in head.get(offset..close).unwrap_or_default().split(',') {
        let name = entry
            .split_once(" as ")
            .map_or(entry, |(name, _alias)| name);
        let start = offset + name.len() - name.trim_start().len();
        let column = line
            .get(..start)
            .map_or(1, |before| before.chars().count() + 1);
        names.push((name.trim(), column));
        offset += entry.len() + 1;
    }
    names
}

/// Returns the names that a module exports, as the runtime does: the
/// names of its export lines at the top level, or each function that it
/// defines if it has none there. The names of the export lines in a function
/// that the module can call also count, because the call can run them when
/// the module loads. The body function of a function with an `ensures`
/// clause is not an export.
///
/// Returns `None` if `lsc` cannot know the exports: the module is a
/// declaration file, `lsc` cannot read or parse it, it has an export line
/// in a branch, a loop, or a group at the top level, or it runs code that
/// `lsc` cannot see, such as `eval`.
fn module_exports(script: &Script<'_>, import: &Import<'_>) -> Option<BTreeSet<String>> {
    if is_declaration_file(&import.specifier) {
        return None;
    }
    let source = import.module_source(script)?;
    let program = crate::parse(&lucash_syntax::translate(&source)).ok()?;
    let found = calls::walk(&program);
    let blocks = numbers::block_names(&found, &lucash_syntax::typed_functions(&source));
    if found
        .commands
        .iter()
        .any(|command| runs_unknown_code(command, &blocks))
    {
        return None;
    }
    let lines = export_lines::read(&program, &found, &source)?;
    let mut exported = if lines.top.is_empty() {
        defined_functions(&found)
    } else {
        lines.top
    };
    exported.extend(lines.called);
    Some(exported)
}

/// Returns the name of each function that a module defines, at any depth.
fn defined_functions(found: &Found<'_>) -> BTreeSet<String> {
    found
        .functions
        .iter()
        .map(|definition| definition.fname.value.clone())
        .filter(|name| !name.starts_with(BODY_PREFIX) && !name.starts_with(BLOCK_PREFIX))
        .collect()
}

/// Returns `true` for a command that can define a function or an export
/// that `lsc` cannot see: `eval`, also after `builtin` or `command`, or a
/// command name from an expansion. The expansion of a `block` parameter
/// alone runs a function of the caller, so it does not count.
fn runs_unknown_code(command: &SimpleCommand, blocks: &BTreeSet<&str>) -> bool {
    let Some((name, _arguments)) = words::invocation(command) else {
        return false;
    };
    brush_parser::unquote_str(&name.value) == "eval"
        || (expansions::has_expansion(&name.value) && !strong::is_block(&name.value, blocks))
}

#[cfg(test)]
mod tests;
