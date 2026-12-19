//! The `lv` and `lvx` names of the `lucash` binary. The binary reads the
//! name that started it, the same way busybox does.

use std::{ffi::OsStr, io::Write, path::Path};

use crate::{
    project::Project,
    settings::{Mode, Settings},
    tool::Tools,
};

/// The usage of `lv`.
pub const USAGE: &str = "\
usage: lv [--offline] COMMAND
  lv run SCRIPT [ARGUMENT...]   run a script, the same as lucash SCRIPT
  lv add SPECIFIER              add a package to lucash.toml and lock it
  lv remove NAME                remove a package from lucash.toml
  lv lock                       resolve the packages and write lucash.lock
  lv sync                       fetch each locked package into the cache
  lv vendor                     copy the locked packages into lucash_modules
  lv tool install SPECIFIER|NAME
                                install the commands of a package
  lv help                       print this text
lvx [--offline] SPECIFIER|NAME [ARGUMENT...] runs a command of a package.
";

/// The usage of `lvx`.
pub const LVX_USAGE: &str = "usage: lvx [--offline] SPECIFIER|NAME [ARGUMENT...]\n";

/// What the binary does after it reads its command line.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Dispatch {
    /// Run the shell with these words as its command line.
    Shell(Vec<String>),
    /// Exit with this status. The command is done.
    Exit(u8),
}

/// The world of one run of the binary.
pub struct Context<'context> {
    /// The current folder.
    pub directory: &'context Path,
    /// The real path of the running binary.
    pub executable: &'context Path,
    /// Returns the value of an environment variable, if it is set.
    pub variable: &'context dyn Fn(&str) -> Option<String>,
}

/// Where a command writes its output and its errors.
pub struct Terminal<'terminal> {
    /// The output.
    pub output: &'terminal mut dyn Write,
    /// The errors.
    pub errors: &'terminal mut dyn Write,
}

/// Returns what the binary does for a command line. The base name of the
/// first word picks the command: `lv`, `lvx`, or the shell.
pub fn dispatch(
    arguments: &[String],
    context: &Context<'_>,
    output: &mut dyn Write,
    errors: &mut dyn Write,
) -> Dispatch {
    let name = arguments
        .first()
        .and_then(|first| Path::new(first).file_name())
        .and_then(OsStr::to_str)
        .unwrap_or_default();
    let words = arguments.get(1..).unwrap_or_default();
    let mut terminal = Terminal { output, errors };
    match name {
        "lv" => lv(words, context, &mut terminal),
        "lvx" => lvx(words, context, &mut terminal),
        _ => Dispatch::Shell(arguments.to_vec()),
    }
}

/// Splits a first `--offline` word from the other words.
fn offline_word(words: &[String]) -> (Option<String>, &[String]) {
    match words.split_first() {
        Some((first, rest)) if first == "--offline" => (Some(first.clone()), rest),
        Some(_) | None => (None, words),
    }
}

/// Returns whether a word asks for the usage text.
fn is_help_flag(word: &str) -> bool {
    matches!(word, "--help" | "-h")
}

fn lvx(words: &[String], context: &Context<'_>, terminal: &mut Terminal<'_>) -> Dispatch {
    let (offline, words) = offline_word(words);
    let Some((word, arguments)) = words.split_first() else {
        let _ = write!(terminal.errors, "{LVX_USAGE}");
        return Dispatch::Exit(2);
    };
    if is_help_flag(word) {
        let _ = write!(terminal.output, "{LVX_USAGE}");
        return Dispatch::Exit(0);
    }
    let file = settings(context, offline.as_ref()).and_then(|settings| {
        Tools {
            directory: context.directory,
            settings: &settings,
            executable: context.executable,
        }
        .command(word)
    });
    match file {
        Ok(file) => {
            let shell = std::iter::once(String::from("lucash")).chain(offline);
            let file = std::iter::once(file.display().to_string());
            Dispatch::Shell(shell.chain(file).chain(arguments.iter().cloned()).collect())
        }
        Err(message) => {
            let _ = writeln!(terminal.errors, "lvx: {message}");
            Dispatch::Exit(1)
        }
    }
}

fn lv(words: &[String], context: &Context<'_>, terminal: &mut Terminal<'_>) -> Dispatch {
    let (offline, words) = offline_word(words);
    let Some((command, rest)) = words.split_first() else {
        let _ = write!(terminal.errors, "{USAGE}");
        return Dispatch::Exit(2);
    };
    match command.as_str() {
        "run" => {
            let shell = std::iter::once(String::from("lucash")).chain(offline);
            Dispatch::Shell(shell.chain(rest.iter().cloned()).collect())
        }
        "help" | "--help" | "-h" => {
            let _ = write!(terminal.output, "{USAGE}");
            Dispatch::Exit(0)
        }
        "lucash" => fail(
            terminal,
            "`lv lucash install` comes in phase 3 (spec section 10.6), and it is not built yet",
        ),
        "tool" => tool_command(rest, context, offline.as_ref(), terminal),
        "add" | "remove" | "lock" | "sync" | "vendor" => {
            if let Some(usage) = wrong_usage(command, rest.len()) {
                return fail(terminal, &format!("usage: {usage}"));
            }
            let outcome = settings(context, offline.as_ref())
                .and_then(|settings| project_command(command, rest, context.directory, settings));
            report(terminal, outcome)
        }
        unknown => {
            let _ = write!(terminal.errors, "lv: unknown command `{unknown}`\n{USAGE}");
            Dispatch::Exit(2)
        }
    }
}

/// `lv tool install SPECIFIER|NAME`.
fn tool_command(
    rest: &[String],
    context: &Context<'_>,
    offline: Option<&String>,
    terminal: &mut Terminal<'_>,
) -> Dispatch {
    let [install, word] = rest else {
        return fail(terminal, "usage: lv tool install SPECIFIER|NAME");
    };
    if install != "install" {
        return fail(terminal, "usage: lv tool install SPECIFIER|NAME");
    }
    let outcome = settings(context, offline).and_then(|settings| {
        Tools {
            directory: context.directory,
            settings: &settings,
            executable: context.executable,
        }
        .install(word)
    });
    report(terminal, outcome)
}

/// Returns the usage of a project command with the wrong count of words.
fn wrong_usage(command: &str, count: usize) -> Option<String> {
    match (command, count) {
        ("add" | "remove", 1) | ("lock" | "sync" | "vendor", 0) => None,
        ("add", _) => Some(String::from("lv add SPECIFIER")),
        ("remove", _) => Some(String::from("lv remove NAME")),
        (other, _) => Some(format!("lv {other}")),
    }
}

/// Returns the settings from the environment, and offline mode for the
/// `--offline` word.
fn settings(context: &Context<'_>, offline: Option<&String>) -> Result<Settings, String> {
    let settings = Settings::from_variables(context.variable)?;
    Ok(match offline {
        Some(_) => Settings {
            mode: Mode::Offline,
            ..settings
        },
        None => settings,
    })
}

fn project_command(
    command: &str,
    rest: &[String],
    directory: &Path,
    settings: Settings,
) -> Result<String, String> {
    let word = rest.first().map_or("", String::as_str);
    match command {
        "add" => Project::find_or_new(directory, settings)
            .add(word)
            .map(|text| line(&text)),
        "remove" => Project::find(directory, settings)?
            .remove(word)
            .map(|text| line(&text)),
        "lock" => Project::find(directory, settings)?.lock(),
        "sync" => {
            let count = Project::find(directory, settings)?.sync()?;
            Ok(line(&format!("synced {}", packages(count))))
        }
        _ => {
            let count = Project::find(directory, settings)?.vendor()?;
            Ok(line(&format!(
                "vendored {} into lucash_modules",
                packages(count)
            )))
        }
    }
}

fn line(text: &str) -> String {
    format!("{text}\n")
}

fn packages(count: usize) -> String {
    match count {
        1 => String::from("1 package"),
        count => format!("{count} packages"),
    }
}

/// Writes the output of a command, or its error with status 1.
fn report(terminal: &mut Terminal<'_>, outcome: Result<String, String>) -> Dispatch {
    match outcome {
        Ok(text) => {
            let _ = write!(terminal.output, "{text}");
            Dispatch::Exit(0)
        }
        Err(message) => {
            let _ = writeln!(terminal.errors, "lv: {message}");
            Dispatch::Exit(1)
        }
    }
}

fn fail(terminal: &mut Terminal<'_>, message: &str) -> Dispatch {
    let _ = writeln!(terminal.errors, "lv: {message}");
    Dispatch::Exit(2)
}
