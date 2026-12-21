//! The calls of a function whose last parameter is a block.

use brush_parser::ast::SimpleCommand;
use lucash_syntax::{BLOCK_PREFIX, BLOCK_TYPE, TypedFunction};

use crate::{Diagnostic, words::call_arguments};

/// Returns an error for a call that has too few arguments to hold the block
/// of a function whose last parameter is a block. A call whose last
/// argument is the function that lucash made for its block has that
/// block, so the check of the number of arguments reports the problem.
/// The runtime checks the other calls, because an argument can name any
/// function.
pub fn check(file: &str, function: &TypedFunction, command: &SimpleCommand) -> Option<Diagnostic> {
    let name = command.word_or_name.as_ref()?;
    if function.parameter_types.last()? != BLOCK_TYPE {
        return None;
    }
    let needed = function
        .parameter_types
        .iter()
        .filter(|type_name| !type_name.starts_with("..."))
        .count();
    let given = call_arguments(command).count();
    let has_block = call_arguments(command)
        .last()
        .flatten()
        .is_some_and(|word| word.value.starts_with(BLOCK_PREFIX));
    if given >= needed || has_block {
        return None;
    }
    let start = &name.loc.as_ref()?.start;
    let message = format!(
        "the call of `{}` has no block; add `do … done`",
        function.name
    );
    Some(Diagnostic::at(file, start.line, start.column, message))
}
