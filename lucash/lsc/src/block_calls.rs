//! The calls of a function whose last parameter is a block.

use brush_parser::ast::{SimpleCommand, Word};
use lucash_syntax::{BLOCK_PREFIX, BLOCK_TYPE, TypedFunction};

use crate::{Diagnostic, words::call_arguments};

/// Returns an error for a call of a function whose last parameter is a
/// block, when the call has no block: it has too few arguments to hold
/// the block, or its last argument is a process substitution, which gives
/// a path and not a function. A call whose last argument is the function
/// that lucash made for its block has that block, so the check of the
/// number of arguments reports the problem. A call with too many
/// arguments also gets that check. The runtime checks the other calls,
/// because an argument can name any function.
pub fn check(file: &str, function: &TypedFunction, command: &SimpleCommand) -> Option<Diagnostic> {
    let name = command.word_or_name.as_ref()?;
    if function.parameter_types.last()? != BLOCK_TYPE {
        return None;
    }
    let arguments: Vec<Option<&Word>> = call_arguments(command).collect();
    let needed = positional(function).count();
    let too_many =
        positional(function).count() == function.parameter_types.len() && arguments.len() > needed;
    let last = arguments.last().copied();
    let has_block = last
        .flatten()
        .is_some_and(|word| word.value.starts_with(BLOCK_PREFIX));
    let substitution = matches!(last, Some(None));
    let too_few = arguments.len() < needed && !has_block;
    if !too_few && (!substitution || too_many) {
        return None;
    }
    let start = &name.loc.as_ref()?.start;
    let message = format!(
        "the call of `{}` has no block; add `do … done`",
        function.name
    );
    Some(Diagnostic::at(file, start.line, start.column, message))
}

/// Returns the type of each parameter that is not a rest parameter.
fn positional(function: &TypedFunction) -> impl Iterator<Item = &String> {
    function
        .parameter_types
        .iter()
        .filter(|type_name| !type_name.starts_with("..."))
}
