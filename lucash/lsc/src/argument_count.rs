//! The check of the number of arguments of a call of a typed function or
//! of a declared command.

use brush_parser::ast::{SimpleCommand, Word};
use lucash_syntax::TypedFunction;

use crate::{Diagnostic, word_count};

/// The number of arguments that a function takes.
struct Range {
    /// The number of arguments up to the last parameter that needs one. A
    /// parameter with a default value or `?` before a required parameter
    /// still needs its word, because each argument binds by its position.
    least: usize,
    /// The number of parameters, or `None` for a rest parameter.
    most: Option<usize>,
}

impl Range {
    fn of(function: &TypedFunction) -> Self {
        let positional = |type_name: &&String| !type_name.starts_with("...");
        let last_required = function
            .parameter_types
            .iter()
            .zip(&function.takes_empty)
            .rposition(|(type_name, takes_empty)| positional(&type_name) && !takes_empty);
        let least = last_required.map_or(0, |index| {
            function
                .parameter_types
                .iter()
                .take(index + 1)
                .filter(positional)
                .count()
        });
        let most = function
            .parameter_types
            .iter()
            .all(|type_name| positional(&type_name))
            .then_some(function.parameter_types.len());
        Self { least, most }
    }

    /// Returns the reason why a call with `count` arguments does not fit.
    fn mismatch(&self, count: usize) -> Option<String> {
        let exact = self.most == Some(self.least);
        if count < self.least {
            let bound = if exact { "" } else { "at least " };
            return Some(format!("{bound}{}", arguments(self.least)));
        }
        let most = self.most.filter(|most| count > *most)?;
        let bound = if exact { "" } else { "at most " };
        Some(format!("{bound}{}", arguments(most)))
    }
}

fn arguments(count: usize) -> String {
    match count {
        0 => String::from("no arguments"),
        1 => String::from("1 argument"),
        _ => format!("{count} arguments"),
    }
}

/// The start of the name of each helper that the translated bash calls.
const HELPER_PREFIX: &str = "__lucash_";

/// Returns an error at the name of a call that gives too few or too many
/// arguments. lsc counts only a call where each argument gives exactly one
/// word, so a call with `"$@"`, an unquoted expansion, or a glob gets no
/// error. `source` is the text of the script.
pub fn check(
    file: &str,
    source: &str,
    function: &TypedFunction,
    command: &SimpleCommand,
) -> Option<Diagnostic> {
    let name = command.word_or_name.as_ref()?;
    if is_helper_call(source, name) {
        return None;
    }
    let count = word_count::known_count(command)?;
    let takes = Range::of(function).mismatch(count)?;
    let start = &name.loc.as_ref()?.start;
    let message = format!(
        "`{}` takes {takes}, but the call gives {count}",
        function.name
    );
    Some(Diagnostic::at(file, start.line, start.column, message))
}

/// Returns `true` for a call that the translator wrote: a call of a
/// helper, such as `__lucash_condition`, whose name is not on its line of
/// the source. A typed function that shadows a helper gets these calls.
fn is_helper_call(source: &str, name: &Word) -> bool {
    let Some(location) = &name.loc else {
        return false;
    };
    let text = name.value.as_str();
    text.starts_with(HELPER_PREFIX)
        && !source
            .lines()
            .nth(location.start.line.saturating_sub(1))
            .is_some_and(|line| line.contains(text))
}

#[cfg(test)]
mod block_tests;
#[cfg(test)]
mod import_tests;
#[cfg(test)]
mod tests;
