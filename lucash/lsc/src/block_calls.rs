//! The calls of a function whose last parameter is a block.

use brush_parser::ast::SimpleCommand;
use lucash_syntax::{BLOCK_TYPE, TypedFunction};

use crate::Diagnostic;

/// Returns an error for a call that has too few arguments to hold the block
/// of a function whose last parameter is a block. The runtime checks the
/// other calls, because an argument can name any function.
pub fn check(
    file: &str,
    functions: &[TypedFunction],
    command: &SimpleCommand,
) -> Option<Diagnostic> {
    let name = command.word_or_name.as_ref()?;
    let function = functions
        .iter()
        .find(|function| function.name == name.value.trim_end_matches('\r'))?;
    if function.parameter_types.last()? != BLOCK_TYPE {
        return None;
    }
    let needed = function
        .parameter_types
        .iter()
        .filter(|type_name| !type_name.starts_with("..."))
        .count();
    if crate::arguments(command).count() >= needed {
        return None;
    }
    let start = &name.loc.as_ref()?.start;
    let message = format!(
        "the call of `{}` has no block; add `do … done`",
        function.name
    );
    Some(Diagnostic::at(file, start.line, start.column, message))
}
