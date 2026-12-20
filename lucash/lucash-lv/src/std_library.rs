//! The standard library: the lucash modules in `lucash/std`, which ship
//! inside the binaries. A script imports one with `std:NAME`, for example
//! `import { run-cli } from "std:cli"`.
//!
//! The runtime runs a module from a file, so that `BASH_SOURCE`, the place
//! of an error, and the relative imports between the modules work. Thus it
//! writes the modules once into the cache, in a folder whose name is the
//! hash of their text. lsc never writes, so it reads the text here.

use std::{
    fs,
    path::{Path, PathBuf},
    sync::{Mutex, PoisonError},
    time::{SystemTime, UNIX_EPOCH},
};

use crate::{cache::Cache, sha256::Sha256};

/// Each file of the standard library: its path in the folder, and its text.
pub(crate) const FILES: &[(&str, &str)] = &[
    ("cli.lsh", include_str!("../../std/cli.lsh")),
    ("cli/help.lsh", include_str!("../../std/cli/help.lsh")),
];

const SCHEME: &str = "std:";

/// The folder that a process without a cache folder writes, once.
static PRIVATE_FOLDER: Mutex<Option<PathBuf>> = Mutex::new(None);

/// Returns `true` if the text of an import names a standard module.
pub fn is_std(specifier: &str) -> bool {
    specifier.starts_with(SCHEME)
}

/// Returns the name of the module of a `std:` specifier, or the reason
/// why lucash has no such module. A name has lowercase letters, digits,
/// and `-`.
pub fn module_name(specifier: &str) -> Result<&str, String> {
    let name = specifier.strip_prefix(SCHEME).unwrap_or(specifier);
    let valid = name.starts_with(|character: char| character.is_ascii_lowercase())
        && name.chars().all(|character| {
            character.is_ascii_lowercase() || character.is_ascii_digit() || character == '-'
        });
    if valid && text(name).is_some() {
        return Ok(name);
    }
    Err(format!("lucash has no standard module named {name}"))
}

/// Returns the text of a standard module.
pub fn text(name: &str) -> Option<&'static str> {
    let path = format!("{name}.lsh");
    FILES
        .iter()
        .find(|(file, _text)| *file == path)
        .map(|(_file, text)| *text)
}

/// Returns the names of the standard modules: the files at the top of the
/// folder. A file in a subfolder is a part of a module.
pub fn names() -> Vec<&'static str> {
    FILES
        .iter()
        .filter(|(file, _text)| !file.contains('/'))
        .filter_map(|(file, _text)| file.strip_suffix(".lsh"))
        .collect()
}

/// Returns the hex SHA-256 of each path and text of the standard library.
pub fn digest() -> String {
    digest_of(FILES)
}

pub(crate) fn digest_of(files: &[(&str, &str)]) -> String {
    let mut hasher = Sha256::new();
    for (path, text) in files {
        hasher.update(path.as_bytes());
        hasher.update(&[0]);
        hasher.update(text.as_bytes());
        hasher.update(&[0]);
    }
    hasher.finish_hex()
}

/// Returns the path of the file of a standard module.
///
/// With a cache folder, the modules are in `std/sha256-<digest>` of the
/// cache. Without one, they are in a new private folder of this process,
/// because a folder with a known name in a shared temporary folder is not
/// safe.
pub fn module_path(cache: Option<&Path>, name: &str) -> Result<PathBuf, String> {
    let folder = match cache {
        Some(root) => cached_folder(root, FILES)?,
        None => private_folder()?,
    };
    Ok(folder.join(format!("{name}.lsh")))
}

/// Returns the folder of the files in the cache, and writes it first if the
/// cache does not have it. Only a complete copy gets the name of the
/// folder, so two writers at the same time both succeed.
pub(crate) fn cached_folder(root: &Path, files: &[(&str, &str)]) -> Result<PathBuf, String> {
    let target = root
        .join("std")
        .join(format!("sha256-{}", digest_of(files)));
    if target.is_dir() {
        return Ok(target);
    }
    let staging = Cache::new(root).staging()?;
    write_files(staging.path(), files)?;
    let parent = root.join("std");
    fs::create_dir_all(&parent).map_err(|error| cannot_write(&parent, &error))?;
    match fs::rename(staging.path(), &target) {
        Ok(()) => Ok(target),
        Err(_error) if target.is_dir() => Ok(target),
        Err(error) => Err(cannot_write(&target, &error)),
    }
}

/// Returns the private folder of this process, and writes it the first
/// time. The lock stays while the folder is written, so the threads of the
/// process write one folder.
fn private_folder() -> Result<PathBuf, String> {
    let mut known = PRIVATE_FOLDER
        .lock()
        .unwrap_or_else(PoisonError::into_inner);
    let folder = if let Some(folder) = known.as_ref() {
        folder.clone()
    } else {
        let folder = new_private_folder()?;
        *known = Some(folder.clone());
        folder
    };
    drop(known);
    Ok(folder)
}

fn new_private_folder() -> Result<PathBuf, String> {
    let nanoseconds = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map_or(0, |time| time.as_nanos());
    let folder =
        std::env::temp_dir().join(format!("lucash-std-{}-{nanoseconds}", std::process::id()));
    fs::create_dir(&folder).map_err(|error| cannot_write(&folder, &error))?;
    write_files(&folder, FILES)?;
    Ok(folder)
}

fn write_files(folder: &Path, files: &[(&str, &str)]) -> Result<(), String> {
    for (path, text) in files {
        let file = folder.join(path);
        if let Some(parent) = file.parent() {
            fs::create_dir_all(parent).map_err(|error| cannot_write(parent, &error))?;
        }
        fs::write(&file, text).map_err(|error| cannot_write(&file, &error))?;
    }
    Ok(())
}

fn cannot_write(path: &Path, error: &std::io::Error) -> String {
    format!("cannot write {}: {error}", path.display())
}
