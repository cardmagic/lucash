//! The hook that rewrites each program before the parser reads it.

use std::{path::Path, sync::OnceLock};

/// A program that the parser is about to read, and where it comes from.
pub struct SourceText<'text> {
    /// The text of the program.
    pub text: &'text str,
    /// The absolute path of a script file, or `None` for a command string.
    pub path: Option<&'text Path>,
    /// `true` if the shell is interactive.
    pub interactive: bool,
}

/// Rewrites the text of a program before the parser reads it.
pub type SourceTransform = fn(&SourceText<'_>) -> String;

static SOURCE_TRANSFORM: OnceLock<SourceTransform> = OnceLock::new();

/// Sets the transform that rewrites each program in this process before it is
/// parsed. Returns `false` if a transform was set before.
pub fn set_source_transform(transform: SourceTransform) -> bool {
    SOURCE_TRANSFORM.set(transform).is_ok()
}

/// Returns the transform that [`set_source_transform`] set, if any.
pub(crate) fn source_transform() -> Option<SourceTransform> {
    SOURCE_TRANSFORM.get().copied()
}
