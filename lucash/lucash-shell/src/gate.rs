//! The gate: lucash runs no line of a strict or strong file that has type
//! errors.

use std::path::Path;

use brush_core::SourceText;
use lsc::{Diagnostic, Level, Mode, Script};
use lucash_lv::settings::Settings;

use crate::{
    flags,
    gate_cache::{self, GateCache},
};

/// Returns the bash text to run for a program. For a strict or strong
/// program with type errors, the text prints the errors and stops instead.
/// The path of a script file finds the modules that it imports. The checks
/// of the `needs` lines come before the first line. With `--posix-bash`, the
/// program stays as it is.
pub fn transform(source: &SourceText<'_>) -> String {
    if flags::posix_bash() {
        return source.text.to_owned();
    }
    rejection(source).unwrap_or_else(|| {
        let file = source.path.map(|path| {
            path.canonicalize()
                .unwrap_or_else(|_error| path.to_path_buf())
        });
        lucash_syntax::session::record_signatures(file.as_deref(), source.text);
        let checks = lucash_syntax::needs::checks(source.text);
        checks + &lucash_syntax::translate_in_session(source.text)
    })
}

fn rejection(source: &SourceText<'_>) -> Option<String> {
    let floor = match floor(source) {
        Ok(floor) => floor,
        Err(message) => {
            let line = format!("printf '%s\\n' {} >&2", single_quoted(&message));
            return Some(stopped(vec![line]));
        }
    };
    let level = lsc::level(source.text).max(floor);
    if level < Level::Strict {
        return None;
    }
    let diagnostics = diagnostics(source, floor, level);
    if diagnostics.is_empty() {
        return None;
    }
    let mut lines: Vec<String> = diagnostics
        .iter()
        .map(|diagnostic| {
            let detail = single_quoted(&diagnostic.to_string());
            format!("printf '%s%s\\n' \"${{BASH_SOURCE[0]:-$0}}\" {detail} >&2")
        })
        .collect();
    let count = match diagnostics.len() {
        1 => String::from("1 type error"),
        count => format!("{count} type errors"),
    };
    lines.push(format!(
        "printf 'lucash: %s is {} and has %s. No line ran.\\n' \"${{BASH_SOURCE[0]:-$0}}\" '{count}' >&2",
        level.name()
    ));
    Some(stopped(lines))
}

/// Returns the type errors of a program at a level. The cache of the gate
/// answers for files that passed a check before.
fn diagnostics(source: &SourceText<'_>, floor: Level, level: Level) -> Vec<Diagnostic> {
    let script = Script {
        name: "",
        path: source.path.unwrap_or_else(|| Path::new("")),
        source: source.text,
        floor,
        packages: package_mode(),
    };
    let mut check = lsc::check_script;
    gate_cache::checked(
        &script,
        level,
        GateCache::from_process().as_ref(),
        &mut check,
    )
}

/// Returns the lowest level of a script file: from its project, and from
/// `--strict`, `--strong`, and `LUCASH_LEVEL`. A command string, such as
/// the text of `eval` or of a command substitution, has no lowest level.
/// An interactive shell uses only the project, so that `LUCASH_LEVEL` cannot
/// stop `~/.bashrc`.
fn floor(source: &SourceText<'_>) -> Result<Level, String> {
    let Some(path) = source.path else {
        return Ok(Level::Off);
    };
    let project = lsc::project_level(path).map_err(|message| format!("lucash: {message}"))?;
    if source.interactive {
        return Ok(project);
    }
    let environment = match std::env::var("LUCASH_LEVEL") {
        Ok(name) if !name.is_empty() => Level::from_name(&name).ok_or_else(|| {
            format!(
                "lucash: LUCASH_LEVEL has an unknown level \"{name}\"; use off, basic, strict, or strong"
            )
        })?,
        Ok(_) | Err(_) => Level::Off,
    };
    Ok(project.max(environment).max(flags::level()))
}

/// Returns how the gate gets the packages of a file: from the network, as
/// the runtime does, unless lucash is offline.
fn package_mode() -> Mode {
    Settings::from_process().map_or(Mode::Online, |settings| settings.mode)
}

/// Ends the lines that stop a program: a `return` at an interactive prompt,
/// and an `exit` in a script.
fn stopped(mut lines: Vec<String>) -> String {
    lines.push(String::from("[[ $- == *i* ]] && return 2"));
    lines.push(String::from("exit 2\n"));
    lines.join("\n")
}

fn single_quoted(text: &str) -> String {
    format!("'{}'", text.replace('\'', "'\\''"))
}
