//! The command line of `lsc`: `lsc [--level LEVEL] FILE...`.

use crate::Level;

/// The usage line of `lsc`.
pub const USAGE: &str = "usage: lsc [--level LEVEL] FILE...";

/// What one run of `lsc` checks.
pub struct Options {
    /// The lowest level of each file.
    pub floor: Level,
    /// The files to check.
    pub paths: Vec<String>,
}

/// Parses the arguments of `lsc` and the value of `LUCASH_LEVEL`. The
/// highest level applies. An empty `LUCASH_LEVEL` sets no level. Returns
/// the message for standard error if the command line is not valid.
pub fn parse(arguments: &[String], environment_level: Option<&str>) -> Result<Options, String> {
    let mut floor = match environment_level.filter(|name| !name.is_empty()) {
        Some(name) => parse_level("LUCASH_LEVEL", name)?,
        None => Level::Off,
    };
    let mut paths = Vec::new();
    let mut words = arguments.iter();
    while let Some(word) = words.next() {
        if word != "--level" {
            paths.push(word.clone());
            continue;
        }
        let name = words.next().ok_or_else(|| String::from(USAGE))?;
        floor = floor.max(parse_level("--level", name)?);
    }
    if paths.is_empty() {
        return Err(String::from(USAGE));
    }
    Ok(Options { floor, paths })
}

fn parse_level(source: &str, name: &str) -> Result<Level, String> {
    Level::from_name(name).ok_or_else(|| {
        format!("lsc: {source} has an unknown level \"{name}\"; use off, basic, strict, or strong")
    })
}
