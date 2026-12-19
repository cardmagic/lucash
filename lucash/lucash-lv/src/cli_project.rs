//! The project commands of `lv`: add, remove, lock, sync, and vendor.

use std::path::Path;

use crate::{project::Project, settings::Settings};

/// Returns the usage of a project command with the wrong count of words.
pub fn wrong_usage(command: &str, count: usize) -> Option<String> {
    match (command, count) {
        ("add" | "remove", 1) | ("lock" | "sync" | "vendor", 0) => None,
        ("add", _) => Some(String::from("lv add SPECIFIER")),
        ("remove", _) => Some(String::from("lv remove NAME")),
        (other, _) => Some(format!("lv {other}")),
    }
}

/// Runs a project command, and returns its output.
pub fn project_command(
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
