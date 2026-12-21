//! Environment variable retrieval for wasm platforms.

/// Retrieves environment variables from the host process.
///
/// A direct passthrough to [`std::env::vars()`]: WASI hosts supply the
/// environment, while targets without one (e.g., `wasm32-unknown-unknown`)
/// yield no variables.
pub(crate) fn get_host_env_vars() -> impl Iterator<Item = (String, String)> {
    std::env::vars()
}

/// The value that an empty `TZ` stands for: none, so the zone is UTC.
pub(crate) const EMPTY_TIME_ZONE: &str = "";

/// Returns the name of the zone at offset 0 for a `TZ` that names no known zone: `None`, for
/// UTC.
pub(crate) const fn unknown_time_zone_name(_tz: &str) -> Option<String> {
    None
}
