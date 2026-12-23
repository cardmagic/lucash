//! Environment variable retrieval for Unix platforms.

/// Retrieves environment variables from the host process.
///
/// On Unix, this is a direct passthrough to [`std::env::vars()`].
pub(crate) fn get_host_env_vars() -> impl Iterator<Item = (String, String)> {
    std::env::vars()
}

/// The value that the C library reads for an empty `TZ`: glibc reads `Universal`. Another C
/// library, such as that of macOS, reads none, so the zone is UTC.
pub(crate) const EMPTY_TIME_ZONE: &str = if cfg!(target_env = "gnu") {
    "Universal"
} else {
    ""
};

/// Returns the name of the zone at offset 0 that the C library takes for a `TZ` that names no
/// zone that it knows, or `None` for UTC. glibc takes the letters at the start of the value,
/// after one optional `:`, when there are at least three of them, and else no name. Another C
/// library, such as that of macOS, takes UTC.
pub(crate) fn unknown_time_zone_name(tz: &str) -> Option<String> {
    if !cfg!(target_env = "gnu") {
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn only_glibc_names_an_unknown_or_empty_zone() {
        let glibc = cfg!(target_env = "gnu");
        assert_eq!(EMPTY_TIME_ZONE, if glibc { "Universal" } else { "" });
        assert_eq!(
            unknown_time_zone_name(":Faraway/Town"),
            glibc.then(|| "Faraway".to_string())
        );
        assert_eq!(unknown_time_zone_name("AB"), glibc.then(String::new));
    }
}
