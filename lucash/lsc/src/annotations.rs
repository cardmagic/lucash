//! The errors in the types of the annotations of a script: a type that does
//! not parse, and an alias name that does not exist.

use std::collections::BTreeSet;

use crate::{
    Diagnostic, Script,
    aliases::{Aliases, problem_at},
    calls::Found,
};

/// The generated commands that hold a type, and the place of the type in
/// their words.
const TYPED_COMMANDS: [(&str, usize); 3] = [
    ("__lucash_check_argument", 3),
    ("__lucash_type", 2),
    ("__lucash_declare", 2),
];

/// Returns an error for each annotation whose type does not resolve. A
/// script that sources other files can use their aliases, so an unknown
/// alias name is not an error there.
pub fn errors(script: &Script<'_>, found: &Found<'_>, aliases: &Aliases) -> Vec<Diagnostic> {
    let errors: BTreeSet<Diagnostic> = found
        .commands
        .iter()
        .filter_map(|command| {
            let name = command.word_or_name.as_ref()?;
            let (_command, index) = TYPED_COMMANDS
                .iter()
                .find(|(known, _index)| *known == name.value)?;
            let word = crate::arguments(command).nth(*index)?;
            let text = brush_parser::unquote_str(&word.value);
            if text.is_empty() {
                return None;
            }
            let problem = aliases.resolve(&text).err()?;
            if problem.name.is_some() && aliases.is_open() {
                return None;
            }
            let start = &name.loc.as_ref()?.start;
            Some(problem_at(script, start.line, Some(start.column), &problem))
        })
        .collect();
    errors.into_iter().collect()
}
