//! `lucash.toml`: the main file, the commands, and the dependencies of a
//! package or a project.

use std::{
    collections::BTreeMap,
    path::{Component, Path, PathBuf},
};

use crate::{cache::write_whole, resolved::quoted, tree::cannot, version::Range};

/// The name of the manifest.
pub const MANIFEST: &str = "lucash.toml";
use crate::extension_manifest::parse_extension;
pub use crate::extension_manifest::{
    MAX_EXTENSION_BINARY, MAX_EXTENSION_DECLARATION, MAX_EXTENSION_MANIFEST, WASM_DECLARATION,
    WASM_MODULE, extension_files,
};

const TABLE: &str = "[dependencies]";

/// The parts of `lucash.toml` that lv reads.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Manifest {
    /// `main` in `[package]`: the module of the package.
    pub main: Option<String>,
    /// True only for the exact supported permissionless WebAssembly ABI.
    pub extension: bool,
    /// `[bin]`: the commands of the package, by name.
    pub bin: BTreeMap<String, String>,
    /// `[dependencies]`: the package specifiers, by name.
    pub dependencies: BTreeMap<String, String>,
    /// `retract` in `[package]`: the ranges of the versions that the author
    /// retracts.
    pub retract: Vec<Range>,
}

impl Manifest {
    /// Reads `lucash.toml` in a folder. A missing file is empty.
    pub fn read(folder: &Path) -> Result<Self, String> {
        let path = folder.join(MANIFEST);
        let Some(text) = read(&path)? else {
            return Ok(Self::default());
        };
        parse(&text).map_err(|message| format!("{}: {message}", path.display()))
    }
}

/// Returns the nearest folder with a `lucash.toml`: the folder or a parent.
pub fn project(start: &Path) -> Option<PathBuf> {
    let absolute = std::path::absolute(start).ok()?;
    absolute
        .ancestors()
        .find(|folder| folder.join(MANIFEST).is_file())
        .map(Path::to_path_buf)
}

/// Sets a dependency in `[dependencies]`, and keeps the other lines.
pub fn set_dependency(folder: &Path, name: &str, specifier: &str) -> Result<(), String> {
    let path = folder.join(MANIFEST);
    let text = read(&path)?.unwrap_or_default();
    let line = format!("{} = {}", key(name), quoted(specifier));
    let mut lines: Vec<String> = text.lines().map(str::to_owned).collect();
    let Some((start, end)) = table(&lines) else {
        return save(&path, &appended(&text, &line));
    };
    match find_key(&lines, (start, end), name).and_then(|index| lines.get_mut(index)) {
        Some(slot) => *slot = line,
        None => lines.insert(last_key(&lines, (start, end)), line),
    }
    save(&path, &joined(&lines))
}

/// Removes a dependency. Returns `false` if there was none with the name.
pub fn remove_dependency(folder: &Path, name: &str) -> Result<bool, String> {
    let path = folder.join(MANIFEST);
    let Some(text) = read(&path)? else {
        return Ok(false);
    };
    let mut lines: Vec<String> = text.lines().map(str::to_owned).collect();
    let Some(index) = table(&lines).and_then(|range| find_key(&lines, range, name)) else {
        return Ok(false);
    };
    lines.remove(index);
    save(&path, &joined(&lines))?;
    Ok(true)
}

fn read(path: &Path) -> Result<Option<String>, String> {
    match std::fs::read_to_string(path) {
        Ok(text) => Ok(Some(text)),
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(None),
        Err(error) => Err(cannot("read", path, &error)),
    }
}

pub(crate) fn parse(text: &str) -> Result<Manifest, String> {
    let table: toml::Table = text
        .parse()
        .map_err(|error: toml::de::Error| error.to_string())?;
    let package = table.get("package").and_then(toml::Value::as_table);
    let main = package
        .and_then(|package| package.get("main"))
        .map(|main| package_path(main).ok_or("`main` must be a path in the package"))
        .transpose()?;
    let retract = package
        .and_then(|package| package.get("retract"))
        .map(ranges)
        .transpose()?
        .unwrap_or_default();
    let bin = entries(&table, "bin", |name, value| {
        if !is_command_name(name) {
            return Err(format!("`{name}` in [bin] must be a plain command name"));
        }
        package_path(value)
            .ok_or_else(|| format!("`{name}` in [bin] must be a path in the package"))
    })?;
    let extension = parse_extension(&table, main.as_deref(), &bin)?;
    let dependencies = entries(&table, "dependencies", |name, value| {
        value
            .as_str()
            .map(str::to_owned)
            .ok_or_else(|| format!("`{name}` in [dependencies] must be text"))
    })?;
    Ok(Manifest {
        main,
        extension,
        bin,
        dependencies,
        retract,
    })
}

/// Reads `retract`: a list of version ranges.
fn ranges(value: &toml::Value) -> Result<Vec<Range>, String> {
    let message = || String::from("`retract` in [package] must be a list of version ranges");
    value
        .as_array()
        .ok_or_else(message)?
        .iter()
        .map(|entry| {
            let text = entry.as_str().ok_or_else(message)?;
            Range::parse(text).map_err(|_reason| message())
        })
        .collect()
}

fn entries(
    table: &toml::Table,
    name: &str,
    check: impl Fn(&str, &toml::Value) -> Result<String, String>,
) -> Result<BTreeMap<String, String>, String> {
    let Some(section) = table.get(name).and_then(toml::Value::as_table) else {
        return Ok(BTreeMap::new());
    };
    section
        .iter()
        .map(|(key, value)| Ok((key.clone(), check(key, value)?)))
        .collect()
}

/// Returns `true` for a name that can be a file in the folder for
/// commands: letters, digits, `.`, `-`, and `_`, but not `.` or `..`.
fn is_command_name(name: &str) -> bool {
    let allowed = |character: char| character.is_ascii_alphanumeric() || "._-".contains(character);
    !name.is_empty() && name != "." && name != ".." && name.chars().all(allowed)
}

/// Returns the text of a relative path that stays in the package.
fn package_path(value: &toml::Value) -> Option<String> {
    let text = value.as_str().filter(|text| !text.is_empty())?;
    Path::new(text)
        .components()
        .all(|part| matches!(part, Component::Normal(_) | Component::CurDir))
        .then(|| text.to_owned())
}

/// Returns the lines of `[dependencies]`: from after its header to the next
/// header or the end.
fn table(lines: &[String]) -> Option<(usize, usize)> {
    let start = lines.iter().position(|line| line.trim() == TABLE)? + 1;
    let end = lines
        .iter()
        .enumerate()
        .skip(start)
        .find(|(_index, line)| line.trim_start().starts_with('['))
        .map_or(lines.len(), |(index, _line)| index);
    Some((start, end))
}

fn keys(
    lines: &[String],
    (start, end): (usize, usize),
) -> impl Iterator<Item = (usize, toml::Table)> {
    lines
        .iter()
        .enumerate()
        .take(end)
        .skip(start)
        .filter_map(|(index, line)| Some((index, line.parse::<toml::Table>().ok()?)))
}

fn find_key(lines: &[String], range: (usize, usize), name: &str) -> Option<usize> {
    keys(lines, range)
        .find(|(_index, entry)| entry.contains_key(name))
        .map(|(index, _entry)| index)
}

/// Returns the index after the last key of the table.
fn last_key(lines: &[String], range: (usize, usize)) -> usize {
    keys(lines, range)
        .filter(|(_index, entry)| !entry.is_empty())
        .last()
        .map_or(range.0, |(index, _entry)| index + 1)
}

fn key(name: &str) -> String {
    let bare = name
        .chars()
        .all(|character| character.is_ascii_alphanumeric() || "_-".contains(character));
    if bare { name.to_owned() } else { quoted(name) }
}

fn appended(text: &str, line: &str) -> String {
    let mut result = text.to_owned();
    if !result.is_empty() && !result.ends_with('\n') {
        result.push('\n');
    }
    if !result.is_empty() {
        result.push('\n');
    }
    format!("{result}{TABLE}\n{line}\n")
}

fn joined(lines: &[String]) -> String {
    format!("{}\n", lines.join("\n"))
}

fn save(path: &Path, text: &str) -> Result<(), String> {
    text.parse::<toml::Table>()
        .map_err(|error| format!("{}: {}", path.display(), error.message()))?;
    write_whole(path, text)
}
