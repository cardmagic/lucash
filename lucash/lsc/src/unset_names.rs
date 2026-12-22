//! The rule for names that are not set. Bash reads a name that is not set
//! as empty text, and arithmetic reads it as 0, so a typo such as `$hots`
//! for `$host` runs with an empty value. A name is set in the file when any
//! line sets or declares it, or when a read handles the unset case, such as
//! `${name:?}`. At `strict`, the rule reports a read only when a set name
//! is near it. At `strong`, it reports each read of a name that is not set.

use std::collections::BTreeSet;

use crate::{Diagnostic, Level, Script, calls::Found, shell_variables::is_preset};

use brush_parser::ast::Program;
use expression_uses::expression_uses;
pub use input_commands::sets_mapfile;
pub use module_names::import_names;
use name_uses::{Place, Read, program_uses};
use near_names::near_name;
use read_places::{Lines, locate};

mod arithmetic_uses;
#[cfg(test)]
mod command_tests;
mod expansion_parts;
mod expression_uses;
#[cfg(test)]
mod forms_tests;
mod input_commands;
mod module_names;
mod name_uses;
mod near_names;
#[cfg(test)]
mod near_tests;
#[cfg(test)]
mod place_tests;
mod read_places;
#[cfg(test)]
mod review_tests;
#[cfg(test)]
mod scope_tests;
mod set_commands;
#[cfg(test)]
mod tests;
mod word_uses;

/// Returns an error for each read of a name that the file does not set.
/// `translated` is the bash that the translator made from the script, and
/// `imported` holds the names that its imports give it, or `None` if lsc
/// cannot see them.
pub fn check(
    script: &Script<'_>,
    (program, found, translated): (&Program, &Found<'_>, &str),
    level: Level,
    imported: Option<&BTreeSet<String>>,
) -> Vec<Diagnostic> {
    if level < Level::Strict {
        return Vec::new();
    }
    let Some(imported) = imported else {
        return Vec::new();
    };
    let mut uses = program_uses(program, Place::START);
    uses.extend(expression_uses(found, script.source));
    if uses.unreadable || (level == Level::Strict && uses.unseen) {
        return Vec::new();
    }
    let mut known = uses.sets;
    known.extend(imported.iter().cloned());
    let lines = Lines {
        source: script.source.lines().collect(),
        translated: translated.lines().collect(),
    };
    let errors: BTreeSet<Diagnostic> = uses
        .reads
        .iter()
        .filter(|read| !is_allowed(&read.name, &known))
        .filter_map(|read| error(script.name, read, (&known, &lines), level))
        .collect();
    errors.into_iter().collect()
}

/// Returns `true` if a file runs code that lsc cannot see, which can set
/// any name: `source`, `.`, or `eval`.
pub fn runs_unseen_code(found: &Found<'_>) -> bool {
    found.commands.iter().any(|command| {
        crate::words::invocation(command).is_some_and(|(name, _arguments)| {
            let name = brush_parser::unquote_str(&name.value);
            matches!(name.as_str(), "source" | "." | "eval")
        })
    })
}

/// Returns `true` for a name that the file sets, a variable that the shell
/// or a login sets, or a positional parameter, such as `1` in a lucash
/// template `"$1"`.
fn is_allowed(name: &str, known: &BTreeSet<String>) -> bool {
    known.contains(name)
        || is_preset(name)
        || !name.starts_with(|character: char| character == '_' || character.is_ascii_alphabetic())
}

fn error(
    file: &str,
    read: &Read,
    (known, lines): (&BTreeSet<String>, &Lines<'_>),
    level: Level,
) -> Option<Diagnostic> {
    let near = near_name(&read.name, known.iter().map(String::as_str));
    if near.is_none() && level < Level::Strong {
        return None;
    }
    let place = locate(read, lines);
    let sign = if place.shown.starts_with('$') {
        "$"
    } else {
        ""
    };
    let advice = near.map_or_else(
        || {
            format!(
                "read an input from the environment with `${{{name}:?}}` or `${{{name}:-default}}`",
                name = read.name
            )
        },
        |near| format!("did you mean `{sign}{near}`?"),
    );
    let message = format!("`{}` is not set in this file; {advice}", place.shown);
    Some(Diagnostic::at(file, place.line, place.column, message).in_source())
}
