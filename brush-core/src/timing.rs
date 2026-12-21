//! Command timing, and formatting dates and times.

use crate::error;

struct StopwatchTime {
    now: std::time::SystemTime,
    self_user: std::time::Duration,
    self_system: std::time::Duration,
    children_user: std::time::Duration,
    children_system: std::time::Duration,
}

impl StopwatchTime {
    #[allow(clippy::unchecked_time_subtraction)]
    fn minus(&self, other: &Self) -> Result<StopwatchTiming, error::Error> {
        let user = (self.self_user - other.self_user) + (self.children_user - other.children_user);
        let system =
            (self.self_system - other.self_system) + (self.children_system - other.children_system);

        Ok(StopwatchTiming {
            wall: self.now.duration_since(other.now)?,
            user,
            system,
        })
    }
}

pub(crate) struct Stopwatch {
    start: StopwatchTime,
}

impl Stopwatch {
    pub fn stop(&self) -> Result<StopwatchTiming, error::Error> {
        let end = get_current_stopwatch_time()?;
        end.minus(&self.start)
    }
}
pub(crate) struct StopwatchTiming {
    pub wall: std::time::Duration,
    pub user: std::time::Duration,
    pub system: std::time::Duration,
}

pub(crate) fn start_timing() -> Result<Stopwatch, error::Error> {
    Ok(Stopwatch {
        start: get_current_stopwatch_time()?,
    })
}

fn get_current_stopwatch_time() -> Result<StopwatchTime, error::Error> {
    let now = std::time::SystemTime::now();
    let (self_user, self_system) = crate::sys::resource::get_self_user_and_system_time()?;
    let (children_user, children_system) =
        crate::sys::resource::get_children_user_and_system_time()?;

    Ok(StopwatchTime {
        now,
        self_user,
        self_system,
        children_user,
        children_system,
    })
}

/// Format the given duration in a non-POSIX-y way.
///
/// # Arguments
///
/// * `duration` - The duration to format.
pub fn format_duration_non_posixly(duration: &std::time::Duration) -> String {
    let minutes = duration.as_secs() / 60;
    let seconds = duration.as_secs() % 60;
    let millis = duration.subsec_millis();
    format!("{minutes}m{seconds}.{millis:03}s")
}

/// Format the given duration in a POSIX-y way.
///
/// # Arguments
///
/// * `duration` - The duration to format.
pub fn format_duration_posixly(duration: &std::time::Duration) -> String {
    let seconds = duration.as_secs();
    let ten_millis = duration.subsec_millis() / 10;
    format!("{seconds}.{ten_millis:02}")
}

/// Converts an instant to local time: the one place that decides what "local" means. That's
/// the zone that `tz`, the value of the shell's `TZ`, names, or else the platform's
/// configuration. A POSIX string that names a DST zone without its rules (e.g. `CET-1CEST`)
/// takes the default rules of the C library, `M3.2.0,M11.1.0`. An empty `TZ`, and a `TZ` that
/// can't be resolved, take what the platform's C library takes (see `sys::env`).
pub(crate) fn to_local(timestamp: jiff::Timestamp, tz: Option<&str>) -> jiff::ZonedDateTime {
    let tz = tz.map(|tz| match tz {
        "" => crate::sys::env::EMPTY_TIME_ZONE,
        tz => tz,
    });
    let default_rules = || format!("{},M3.2.0,M11.1.0", tz.unwrap_or_default());
    let zone = jiff::tz::TimeZone::try_system_with_tz_env(tz.map(str::as_bytes))
        .or_else(|_| jiff::tz::TimeZone::posix(&default_rules()))
        .unwrap_or_else(|_| {
            crate::sys::env::unknown_time_zone_name(tz.unwrap_or_default())
                .map_or(jiff::tz::TimeZone::UTC, |name| named_zone(&name))
        });
    timestamp.to_zoned_datetime(zone)
}

/// Returns a zone at offset 0 whose abbreviation is `name`, which may be empty. Its `TZif` data
/// has a version 1 part and a version 2 part, each with one local time type, and no rule after
/// them.
fn named_zone(name: &str) -> jiff::tz::TimeZone {
    let mut part = b"TZif2".to_vec();
    part.extend_from_slice(&[0; 15]);
    for count in [0, 0, 0, 0, 1, name.len() + 1] {
        part.extend_from_slice(&u32::try_from(count).unwrap_or_default().to_be_bytes());
    }
    part.extend_from_slice(&[0; 6]);
    part.extend_from_slice(name.as_bytes());
    part.push(0);
    let data = [part.as_slice(), part.as_slice(), b"\n\n"].concat();
    jiff::tz::TimeZone::tzif(name, &data).unwrap_or(jiff::tz::TimeZone::UTC)
}

/// Formats a date/time with a `strftime`-style format string, as the C library does in
/// the POSIX locale: `%c`, `%x`, `%X`, and `%r` take their POSIX forms, and a directive
/// that can't be rendered is left as written while the rest of the format is still
/// rendered.
pub(crate) fn strftime(datetime: &jiff::ZonedDateTime, format: &str) -> String {
    let config = jiff::fmt::strtime::Config::new()
        .custom(jiff::fmt::strtime::PosixCustom::new())
        .lenient(true);

    // In lenient mode, formatting only fails if writing to the string does, which it can't.
    jiff::fmt::strtime::BrokenDownTime::from(datetime)
        .to_string_with_config(&config, with_zone_abbreviation(datetime, format).as_ref())
        .unwrap_or_default()
}

/// Returns `format` with each `%Z`, also with a `-`, `_`, or `0` flag, replaced by the
/// abbreviation of the zone as the zone has it, such as the `Asia` that glibc takes from an
/// unknown `TZ=Asia/Tokyo`; jiff writes it in upper case.
fn with_zone_abbreviation<'a>(
    datetime: &jiff::ZonedDateTime,
    format: &'a str,
) -> std::borrow::Cow<'a, str> {
    if !format.contains('Z') {
        return std::borrow::Cow::Borrowed(format);
    }
    let info = datetime.time_zone().to_offset_info(datetime.timestamp());
    let abbreviation = info.abbreviation().replace('%', "%%");
    let mut replaced = String::with_capacity(format.len());
    let mut rest = format;
    while let Some(at) = rest.find('%') {
        let (before, directive) = rest.split_at(at);
        replaced.push_str(before);
        let after = directive.get(1..).unwrap_or_default();
        let flags = after.len() - after.trim_start_matches(['-', '_', '0']).len();
        let (flag_text, tail) = after.split_at(flags);
        let mut tail_chars = tail.chars();
        match tail_chars.next() {
            Some('Z') => replaced.push_str(&abbreviation),
            Some(c) => {
                replaced.push('%');
                replaced.push_str(flag_text);
                replaced.push(c);
            }
            None => {
                replaced.push('%');
                replaced.push_str(flag_text);
            }
        }
        rest = tail_chars.as_str();
    }
    replaced.push_str(rest);
    std::borrow::Cow::Owned(replaced)
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::time::Duration;

    #[test]
    fn a_named_zone_has_offset_0_and_its_name() {
        let at = |name| jiff::Timestamp::UNIX_EPOCH.to_zoned_datetime(named_zone(name));
        assert_eq!(strftime(&at(""), "[%Z] %z"), "[] +0000");
        assert_eq!(strftime(&at("Asia"), "[%Z] %z"), "[Asia] +0000");
    }

    #[test]
    fn strftime_writes_the_zone_abbreviation_as_it_is() {
        let zone = jiff::tz::TimeZone::posix("Asia0").unwrap();
        let dt = jiff::Timestamp::UNIX_EPOCH.to_zoned_datetime(zone);
        assert_eq!(strftime(&dt, "%Z %%Z %z"), "Asia %Z +0000");
        assert_eq!(strftime(&dt, "%-Z %_Z %0Z"), "Asia Asia Asia");
    }

    #[test]
    fn test_strftime() {
        let dt: jiff::ZonedDateTime = "2024-12-05T13:04:05.789Z[UTC]".parse().unwrap();
        let cases = [
            ("%Y-%m-%d %H:%M:%S", "2024-12-05 13:04:05"),
            ("%c", "Thu Dec  5 13:04:05 2024"),
            ("%x", "12/05/24"),
            ("%X", "13:04:05"),
            ("%r", "01:04:05 PM"),
            ("%Z", "UTC"),
            // Unknown or incomplete directives are left as written, without
            // dropping the rest of the format.
            ("%F %E %v", "2024-12-05 %E %v"),
            ("%F %", "2024-12-05 %"),
        ];
        for (format, expected) in cases {
            assert_eq!(strftime(&dt, format), expected, "format: {format:?}");
        }
    }

    #[test]
    fn test_format_time() {
        assert_eq!(
            format_duration_non_posixly(&Duration::from_millis(0)),
            "0m0.000s"
        );
        assert_eq!(
            format_duration_non_posixly(&Duration::from_millis(1)),
            "0m0.001s"
        );
        assert_eq!(
            format_duration_non_posixly(&Duration::from_millis(123)),
            "0m0.123s"
        );
        assert_eq!(
            format_duration_non_posixly(&Duration::from_millis(1234)),
            "0m1.234s"
        );
        assert_eq!(
            format_duration_non_posixly(&Duration::from_millis(12345)),
            "0m12.345s"
        );
        assert_eq!(
            format_duration_non_posixly(&Duration::from_millis(123_456)),
            "2m3.456s"
        );
        assert_eq!(
            format_duration_non_posixly(&Duration::from_millis(1_234_567)),
            "20m34.567s"
        );

        assert_eq!(
            format_duration_non_posixly(&Duration::from_micros(1)),
            "0m0.000s"
        );
        assert_eq!(
            format_duration_non_posixly(&Duration::from_micros(999)),
            "0m0.000s"
        );
        assert_eq!(
            format_duration_non_posixly(&Duration::from_micros(1001)),
            "0m0.001s"
        );
    }
}
