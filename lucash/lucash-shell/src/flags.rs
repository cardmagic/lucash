//! The lucash options of the command line: `--strict` and `--strong`.

use std::sync::OnceLock;

use lsc::Level;

static LEVEL: OnceLock<Level> = OnceLock::new();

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

/// Removes `--strict` and `--strong` from the options of the command line,
/// and keeps the highest of their levels. The options end at the script
/// name, `--`, `-`, or `-c`. Each later word stays, so a script can get
/// `--strong` as an argument.
pub fn take_level(arguments: Vec<String>) -> Vec<String> {
    let mut words = arguments.into_iter();
    let mut kept: Vec<String> = words.next().into_iter().collect();
    let mut level = Level::Off;
    while let Some(word) = words.next() {
        if let Some(flag_level) = flag(&word) {
            level = level.max(flag_level);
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

fn flag(word: &str) -> Option<Level> {
    match word {
        "--strict" => Some(Level::Strict),
        "--strong" => Some(Level::Strong),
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
