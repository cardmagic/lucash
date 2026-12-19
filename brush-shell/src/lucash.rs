//! The switch that adds the lucash builtins to each shell that
//! [`crate::entry::run`] builds.

use std::sync::atomic::{AtomicBool, Ordering};

static ENABLED: AtomicBool = AtomicBool::new(false);

/// Adds the lucash builtins to each shell that [`crate::entry::run`] builds.
pub fn enable() {
    ENABLED.store(true, Ordering::Relaxed);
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
