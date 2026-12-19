//! The `--version` line and the `help` line of a product that sets its own
//! version, such as lucash.

use std::sync::OnceLock;

static PRODUCT_VERSION: OnceLock<(&'static str, &'static str)> = OnceLock::new();

/// Sets the version and the homepage of the product, so that `--version`
/// and `help` name the product of [`brush_core::set_product_name`] with its
/// own version. Returns `false` if a version was set before.
pub fn set_product_version(version: &'static str, homepage: &'static str) -> bool {
    PRODUCT_VERSION.set((version, homepage)).is_ok()
}

/// Returns the `--version` line, such as `lucash 0.3.0 (git:abc1234)`.
pub(crate) fn version_text() -> Option<String> {
    let (version, _homepage) = PRODUCT_VERSION.get()?;
    let git = crate::productinfo::PRODUCT_GIT_VERSION;
    Some(format!("{} {version} ({git})", brush_core::product_name()))
}

/// Returns the product line of `help`.
pub(crate) fn display_text() -> Option<String> {
    let (version, homepage) = PRODUCT_VERSION.get()?;
    let git = crate::productinfo::PRODUCT_GIT_VERSION;
    let name = brush_core::product_name();
    Some(format!("{name} version {version} ({git}) - {homepage}"))
}
