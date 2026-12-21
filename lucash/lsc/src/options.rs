//! The command line of `lsc`.

use crate::Level;

/// The usage line of `lsc`.
pub const USAGE: &str = "usage: lsc [--verify] [--level LEVEL] FILE...\n       lsc --audit FILE...";

/// What one run of `lsc` checks.
pub struct Options {
    pub check: Check,
    /// The files to check.
    pub paths: Vec<String>,
}

pub enum Check {
    Types(Level),
    Verify(Level),
    Audit,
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
    let mut floor = None;
    let mut audit = false;
    let mut verify = false;
    let mut paths = Vec::new();
    let mut words = arguments.iter();
    while let Some(word) = words.next() {
        match word.as_str() {
            "--help" | "-h" => return Ok(Action::Help),
            "--version" | "-V" => return Ok(Action::Version),
            "--audit" => audit = true,
            "--verify" => verify = true,
            "--level" => {
                let name = words.next().ok_or_else(|| String::from(USAGE))?;
                floor = Some(
                    floor
                        .unwrap_or(Level::Off)
                        .max(parse_level("--level", name)?),
                );
            }
            _ => paths.push(word.clone()),
        }
    }
    if paths.is_empty() {
        return Err(String::from(USAGE));
    }
    let check = match (audit, verify, floor) {
        (true, false, None) => Check::Audit,
        (true, ..) => {
            return Err("lsc: --audit cannot be combined with --level or --verify".to_owned());
        }
        (false, _, level) => {
            let minimum = type_floor(environment_level, level)?;
            if verify {
                Check::Verify(minimum)
            } else {
                Check::Types(minimum)
            }
        }
    };
    Ok(Action::Check(Options { check, paths }))
}

fn type_floor(environment: Option<&str>, level: Option<Level>) -> Result<Level, String> {
    let floor = level.unwrap_or(Level::Off);
    match environment.filter(|name| !name.is_empty()) {
        Some(name) => Ok(floor.max(parse_level("LUCASH_LEVEL", name)?)),
        None => Ok(floor),
    }
}

fn parse_level(source: &str, name: &str) -> Result<Level, String> {
    Level::from_name(name).ok_or_else(|| {
        format!("lsc: {source} has an unknown level \"{name}\"; use off, basic, strict, or strong")
    })
}
