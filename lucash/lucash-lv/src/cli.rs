//! The `lv` and `lvx` names of the `lucash` binary. The binary reads the
//! name that started it, the same way busybox does.

use std::{ffi::OsStr, io::Write, path::Path};

/// The usage of `lv`.
pub const USAGE: &str = "\
usage: lv [--offline] COMMAND
  lv run SCRIPT [ARGUMENT...]   run a script, the same as lucash SCRIPT
  lv help                       print this text
";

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
        _ => Dispatch::Shell(arguments.to_vec()),
    }
}

fn lv(words: &[String], _context: &Context<'_>, terminal: &mut Terminal<'_>) -> Dispatch {
    let (offline, words) = match words.split_first() {
        Some((first, rest)) if first == "--offline" => (Some(first.clone()), rest),
        Some(_) | None => (None, words),
    };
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
        unknown => {
            let _ = write!(terminal.errors, "lv: unknown command `{unknown}`\n{USAGE}");
            Dispatch::Exit(2)
        }
    }
}

fn fail(terminal: &mut Terminal<'_>, message: &str) -> Dispatch {
    let _ = writeln!(terminal.errors, "lv: {message}");
    Dispatch::Exit(2)
}
