//! The switch that adds the lucash builtins to each shell that
//! [`crate::entry::run`] builds.

use std::sync::{
    OnceLock,
    atomic::{AtomicBool, Ordering},
};

pub(crate) mod version;
pub use version::set_product_version;

static ENABLED: AtomicBool = AtomicBool::new(false);
static ARGUMENT_FILTER: OnceLock<fn(Vec<String>) -> Vec<String>> = OnceLock::new();

/// Adds the lucash builtins to each shell that [`crate::entry::run`] builds,
/// and checks each assignment to a variable with a lucash type.
pub fn enable() {
    ENABLED.store(true, Ordering::Relaxed);
    brush_core::set_value_check(lucash_runtime::typed_value::check);
}

/// Sets the filter that takes the lucash options out of the command line
/// before the brush parser reads it. Returns `false` if a filter was set
/// before.
pub fn set_argument_filter(filter: fn(Vec<String>) -> Vec<String>) -> bool {
    ARGUMENT_FILTER.set(filter).is_ok()
}

/// Returns the command line after the filter that
/// [`set_argument_filter`] set.
pub(crate) fn arguments(arguments: Vec<String>) -> Vec<String> {
    match ARGUMENT_FILTER.get() {
        Some(filter) => filter(arguments),
        None => arguments,
    }
}

pub(crate) fn add_builtins<SE, S>(
    builder: brush_core::ShellBuilder<SE, S>,
) -> brush_core::ShellBuilder<SE, S>
where
    SE: brush_core::ShellExtensions,
    S: brush_core::ShellBuilderState,
{
    if ENABLED.load(Ordering::Relaxed) {
        builder.builtins(lucash_runtime::builtins())
    } else {
        builder
    }
}
