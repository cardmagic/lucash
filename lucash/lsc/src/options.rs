//! The command line of `lsc`: `lsc [--verify] [--level LEVEL] FILE...`.

use crate::Level;

/// The usage line of `lsc`.
pub const USAGE: &str = "usage: lsc [--verify] [--level LEVEL] FILE...";

/// What one run of `lsc` checks.
pub struct Options {
    /// The lowest level of each file.
    pub floor: Level,
    pub verify: bool,
    /// The files to check.
    pub paths: Vec<String>,
}

/// What the command line of `lsc` asks it to do.
pub enum Action {
    /// Check the files of the options.
    Check(Options),
    /// Print the usage line to standard output.
    Help,
    /// Print the version line to standard output.
    Version,
}

/// Parses the arguments of `lsc` and the value of `LUCASH_LEVEL`. The
/// highest level applies. An empty `LUCASH_LEVEL` sets no level. Returns
/// what the command line asks for, or the message for standard error if
/// the command line is not valid.
pub fn parse(arguments: &[String], environment_level: Option<&str>) -> Result<Action, String> {
    let mut floor = match environment_level.filter(|name| !name.is_empty()) {
        Some(name) => parse_level("LUCASH_LEVEL", name)?,
        None => Level::Off,
    };
    let mut verify = false;
    let mut paths = Vec::new();
    let mut words = arguments.iter();
    while let Some(word) = words.next() {
        match word.as_str() {
            "--help" | "-h" => return Ok(Action::Help),
            "--version" | "-V" => return Ok(Action::Version),
            "--verify" => verify = true,
            "--level" => {
                let name = words.next().ok_or_else(|| String::from(USAGE))?;
                floor = floor.max(parse_level("--level", name)?);
            }
            _ => paths.push(word.clone()),
        }
    }
    if paths.is_empty() {
        return Err(String::from(USAGE));
    }
    Ok(Action::Check(Options {
        floor,
        verify,
        paths,
    }))
}

fn parse_level(source: &str, name: &str) -> Result<Level, String> {
    Level::from_name(name).ok_or_else(|| {
        format!("lsc: {source} has an unknown level \"{name}\"; use off, basic, strict, or strong")
    })
}
