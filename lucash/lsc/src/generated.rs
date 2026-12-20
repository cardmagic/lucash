//! The typed function of a function definition in the translated bash.

use lucash_syntax::{BLOCK_PREFIX, TypedFunction, contract::BODY_PREFIX};

/// Returns the typed function that a definition belongs to: the function
/// with that name, or, for the body function of a function with an
/// `ensures` clause, that function.
pub fn typed_function<'functions>(
    functions: &'functions [TypedFunction],
    definition: &str,
) -> Option<&'functions TypedFunction> {
    let name = definition.strip_prefix(BODY_PREFIX).unwrap_or(definition);
    functions.iter().find(|function| function.name == name)
}

/// Returns `true` if the translator made the function for a block on a
/// call: the body of the block, or its thunk.
pub fn is_block(definition: &str) -> bool {
    definition.starts_with(BLOCK_PREFIX)
}
