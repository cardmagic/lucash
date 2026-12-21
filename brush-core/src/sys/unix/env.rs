//! Environment variable retrieval for Unix platforms.

/// Retrieves environment variables from the host process.
///
/// On Unix, this is a direct passthrough to [`std::env::vars()`].
pub(crate) fn get_host_env_vars() -> impl Iterator<Item = (String, String)> {
    std::env::vars()
}

/// Returns the zone that the C library takes for a `TZ` that names no zone that it knows. As
/// glibc does, a value that starts with at least three letters (after an optional `:`) is a
/// zone with those letters as its name and an offset of 0; macOS uses UTC.
pub(crate) fn unknown_time_zone(tz: &str) -> jiff::tz::TimeZone {
    let name: String = tz
        .strip_prefix(':')
        .unwrap_or(tz)
        .chars()
        .take_while(char::is_ascii_alphabetic)
        .collect();
    if cfg!(target_os = "macos") || name.len() < 3 {
        return jiff::tz::TimeZone::UTC;
    }
    jiff::tz::TimeZone::posix(&format!("{name}0")).unwrap_or(jiff::tz::TimeZone::UTC)
}
