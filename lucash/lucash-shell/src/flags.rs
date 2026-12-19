//! The lucash options of the command line: `--strict`, `--strong`,
//! `--offline`, and `--posix-bash`.

use std::sync::{
    OnceLock,
    atomic::{AtomicBool, Ordering},
};

use lsc::Level;

static LEVEL: OnceLock<Level> = OnceLock::new();
static ARGUMENTS: OnceLock<Vec<String>> = OnceLock::new();
static POSIX_BASH: AtomicBool = AtomicBool::new(false);

/// The brush options that take the next word as their value.
const VALUE_OPTIONS: [&str; 12] = [
    "-o",
    "+o",
    "-O",
    "+O",
    "--config",
    "--rcfile",
    "--inherit-fd",
    "--xtrace-file",
    "--input-backend",
    "--load",
    "--debug",
    "--disable-event",
];

/// Sets the command line of the shell, for example `lucash SCRIPT` for
/// `lv run SCRIPT`.
pub fn set_arguments(arguments: Vec<String>) {
    let _ = ARGUMENTS.set(arguments);
}

/// The filter of the command line: the words that [`set_arguments`] set,
/// else the words of the process, without the lucash options.
pub fn filter(arguments: Vec<String>) -> Vec<String> {
    take_flags(ARGUMENTS.get().cloned().unwrap_or(arguments))
}

/// Removes `--strict`, `--strong`, `--offline`, and `--posix-bash` from the
/// options of the command line. It keeps the highest of the levels,
/// `--offline` turns off the network for package imports, and
/// `--posix-bash` turns off the lucash keywords and the gate. The options end at the script
/// name, `--`, `-`, or `-c`. Each later word stays, so a script can get
/// `--strong` as an argument.
fn take_flags(arguments: Vec<String>) -> Vec<String> {
    let mut words = arguments.into_iter();
    let mut kept: Vec<String> = words.next().into_iter().collect();
    let mut level = Level::Off;
    while let Some(word) = words.next() {
        if let Some(flag) = flag(&word) {
            level = flag.apply(level);
            continue;
        }
        let takes_value = VALUE_OPTIONS.contains(&word.as_str());
        let last_option = !takes_value && ends_options(&word);
        kept.push(word);
        if last_option {
            break;
        }
        if takes_value {
            kept.extend(words.next());
        }
    }
    let _ = LEVEL.set(level);
    kept.extend(words);
    kept
}

/// Returns the level that the command line set, or `Level::Off`.
pub fn level() -> Level {
    LEVEL.get().copied().unwrap_or(Level::Off)
}

/// Returns `true` if `--posix-bash` came before the script name or `-c`.
/// The shell then reads each program as bash: no lucash keywords, and no
/// gate.
pub fn posix_bash() -> bool {
    POSIX_BASH.load(Ordering::Relaxed)
}

enum Flag {
    Level(Level),
    Offline,
    PosixBash,
}

impl Flag {
    /// Applies the flag, and returns the level after it.
    fn apply(self, level: Level) -> Level {
        match self {
            Self::Level(flag_level) => level.max(flag_level),
            Self::Offline => {
                lucash_lv::settings::go_offline();
                level
            }
            Self::PosixBash => {
                POSIX_BASH.store(true, Ordering::Relaxed);
                level
            }
        }
    }
}

fn flag(word: &str) -> Option<Flag> {
    match word {
        "--strict" => Some(Flag::Level(Level::Strict)),
        "--strong" => Some(Flag::Level(Level::Strong)),
        "--offline" => Some(Flag::Offline),
        "--posix-bash" => Some(Flag::PosixBash),
        _ => None,
    }
}

/// Returns `true` for a word after which each word is an argument: the
/// script name, `--`, `-`, and `-c` or a group of short options with `c`,
/// such as `-ic`.
fn ends_options(word: &str) -> bool {
    let is_option = word.len() > 1 && word.starts_with(['-', '+']);
    if !is_option || word == "--" {
        return true;
    }
    !word.starts_with("--") && word.contains('c')
}
