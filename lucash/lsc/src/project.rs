//! The level of a project: `level` in the `[types]` table of the nearest
//! `lucash.toml`.

use std::path::{Path, PathBuf};

use crate::Level;

const FILE_NAME: &str = "lucash.toml";

/// Returns the level that the project of a script sets.
///
/// The project is the nearest `lucash.toml` in the folder of the script or
/// in a parent folder. A script outside a project, or a project without a
/// level, gets `Level::Off`. Returns the message of an error in
/// `lucash.toml`.
pub fn project_level(script: &Path) -> Result<Level, String> {
    let Some(config) = find(script) else {
        return Ok(Level::Off);
    };
    let text =
        std::fs::read_to_string(&config).map_err(|error| problem(&config, &error.to_string()))?;
    let table = text
        .parse::<toml::Table>()
        .map_err(|error| problem(&config, error.message()))?;
    let Some(level) = table
        .get("types")
        .and_then(toml::Value::as_table)
        .and_then(|types| types.get("level"))
    else {
        return Ok(Level::Off);
    };
    let name = level
        .as_str()
        .ok_or_else(|| problem(&config, "`level` in the [types] table must be text"))?;
    Level::from_name(name).ok_or_else(|| {
        let message = format!("unknown level \"{name}\"; use off, basic, strict, or strong");
        problem(&config, &message)
    })
}

/// Returns the nearest `lucash.toml` in a parent folder of a script.
pub fn find(script: &Path) -> Option<PathBuf> {
    let absolute = std::path::absolute(script).ok()?;
    absolute
        .ancestors()
        .skip(1)
        .map(|folder| folder.join(FILE_NAME))
        .find(|path| path.is_file())
}

fn problem(config: &Path, message: &str) -> String {
    format!("{}: {message}", config.display())
}
