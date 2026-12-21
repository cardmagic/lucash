//! Environment variable retrieval for Unix platforms.

/// Retrieves environment variables from the host process.
///
/// On Unix, this is a direct passthrough to [`std::env::vars()`].
pub(crate) fn get_host_env_vars() -> impl Iterator<Item = (String, String)> {
    std::env::vars()
}

/// The value that the C library reads for an empty `TZ`: glibc reads `Universal`, and macOS
/// reads none, so the zone is UTC.
pub(crate) const EMPTY_TIME_ZONE: &str = if cfg!(target_os = "macos") {
    ""
} else {
    "Universal"
};

/// Returns the name of the zone at offset 0 that the C library takes for a `TZ` that names no
/// zone that it knows, or `None` for UTC. glibc takes the letters at the start of the value,
/// after one optional `:`, when there are at least three of them, and else no name; macOS
/// takes UTC.
pub(crate) fn unknown_time_zone_name(tz: &str) -> Option<String> {
    if cfg!(target_os = "macos") {
        return None;
    }
    let name: String = tz
        .strip_prefix(':')
        .unwrap_or(tz)
        .chars()
        .take_while(char::is_ascii_alphabetic)
        .collect();
    Some(if name.len() < 3 { String::new() } else { name })
}
