//! Process-wide hooks for the lucash shell. The `lucash` binary sets them
//! before it starts a shell. The `brush` binary sets none of them, so it
//! stays pure bash.

use std::sync::OnceLock;

mod export;
mod frames;
mod functions;
mod json;
mod source;
mod substitution;
mod transform;
mod type_errors;
mod types;

pub(crate) use export::exported_json;
pub(crate) use frames::report_in_frame;
pub use functions::FunctionHooks;
pub(crate) use functions::{defined_function_name, function_name};
pub(crate) use json::json_text;
pub use json::{JsonText, set_json_text};
pub(crate) use source::source_transform;
pub use source::{SourceText, SourceTransform, set_source_transform};
pub use substitution::command_output;
pub(crate) use transform::{transform_reader, transform_string};
pub(crate) use type_errors::{builtin_error, located_message};
pub(crate) use types::checked_update;
pub use types::{ValueCheck, check_value, set_value_check};

static PRODUCT_NAME: OnceLock<&'static str> = OnceLock::new();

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
