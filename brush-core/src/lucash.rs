//! Process-wide hooks for the lucash shell. The `lucash` binary sets them
//! before it starts a shell. The `brush` binary sets none of them, so it
//! stays pure bash.

use std::{path::Path, sync::OnceLock};

mod functions;

pub use functions::FunctionHooks;
pub(crate) use functions::{defined_function_name, function_name};

/// Rewrites the text of a program before the parser reads it. The path is
/// the absolute path of a script file, or `None` for a command string.
pub type SourceTransform = fn(&str, Option<&Path>) -> String;

static SOURCE_TRANSFORM: OnceLock<SourceTransform> = OnceLock::new();
static PRODUCT_NAME: OnceLock<&'static str> = OnceLock::new();

/// Sets the transform that rewrites each program in this process before it is
/// parsed. Returns `false` if a transform was set before.
pub fn set_source_transform(transform: SourceTransform) -> bool {
    SOURCE_TRANSFORM.set(transform).is_ok()
}

/// Returns the transform that [`set_source_transform`] set, if any.
pub(crate) fn source_transform() -> Option<SourceTransform> {
    SOURCE_TRANSFORM.get().copied()
}

/// Sets the product name of the shell in this process.
///
/// The name gives the names of the files of the shell: `~/.<name>rc`,
/// `~/.<name>_history`, and the config folder `<name>`. The default is
/// `brush`. Returns `false` if a name was set before.
pub fn set_product_name(name: &'static str) -> bool {
    PRODUCT_NAME.set(name).is_ok()
}

/// Returns the product name of the shell in this process; see
/// [`set_product_name`].
pub fn product_name() -> &'static str {
    PRODUCT_NAME.get().copied().unwrap_or("brush")
}
