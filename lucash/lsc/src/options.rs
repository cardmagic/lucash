//! The command line of `lsc`.

use crate::Level;

/// The usage line of `lsc`.
pub const USAGE: &str = "usage: lsc [--verify] [--level LEVEL] [--strict] [--strong] [--] FILE...\n       lsc --audit [--] FILE...";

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
    let mut requested = Requested::default();
    let mut words = arguments.iter();
    while let Some(word) = words.next() {
        match word.as_str() {
            "--help" | "-h" => return Ok(Action::Help),
            "--version" | "-V" => return Ok(Action::Version),
            "--audit" => requested.audit = true,
            "--verify" => requested.verify = true,
            "--strict" => requested.raise_floor(Level::Strict),
            "--strong" => requested.raise_floor(Level::Strong),
            "--level" => {
                let name = words.next().ok_or_else(|| String::from(USAGE))?;
                requested.raise_floor(parse_level("--level", name)?);
            }
            "--" => {
                requested.paths.extend(words.cloned());
                break;
            }
            flag if flag.starts_with('-') && flag != "-" => {
                return Err(format!("lsc: unknown option \"{flag}\""));
            }
            _ => requested.paths.push(word.clone()),
        }
    }
    requested.action(environment_level)
}

#[derive(Default)]
struct Requested {
    floor: Option<Level>,
    audit: bool,
    verify: bool,
    paths: Vec<String>,
}

impl Requested {
    fn raise_floor(&mut self, level: Level) {
        self.floor = Some(self.floor.unwrap_or(Level::Off).max(level));
    }

    fn action(self, environment_level: Option<&str>) -> Result<Action, String> {
        if self.paths.is_empty() {
            return Err(String::from(USAGE));
        }
        let check = match (self.audit, self.verify, self.floor) {
            (true, false, None) => Check::Audit,
            (true, ..) => {
                return Err(
                    "lsc: --audit cannot be combined with --level, --strict, --strong, or --verify"
                        .to_owned(),
                );
            }
            (false, _, level) => {
                let minimum = type_floor(environment_level, level)?;
                if self.verify {
                    Check::Verify(minimum)
                } else {
                    Check::Types(minimum)
                }
            }
        };
        Ok(Action::Check(Options {
            check,
            paths: self.paths,
        }))
    }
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
