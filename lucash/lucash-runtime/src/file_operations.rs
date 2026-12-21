//! The file operations of the builtins that lucash adds on WASI, where no
//! program can start: `mkdir`, `rmdir`, `rm`, `touch`, and `mktemp`.

use std::collections::hash_map::RandomState;
use std::fs::{self, FileTimes, OpenOptions};
use std::hash::BuildHasher;
use std::io::{self, ErrorKind};
use std::path::{Path, PathBuf};
use std::time::SystemTime;

const LETTERS: &[u8] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789";
const TRIES: usize = 100;

/// How `rm` removes a path.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Removal {
    /// Ignore a path that does not exist.
    pub force: bool,
    /// Remove a folder and each file in it.
    pub recursive: bool,
}

/// What `mktemp` makes.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Temporary {
    /// An empty file.
    File,
    /// An empty folder.
    Folder,
}

const MESSAGES: [(ErrorKind, &str); 5] = [
    (ErrorKind::NotFound, "no such file or folder"),
    (ErrorKind::AlreadyExists, "it exists"),
    (ErrorKind::PermissionDenied, "permission denied"),
    (ErrorKind::DirectoryNotEmpty, "the folder is not empty"),
    (
        ErrorKind::NotADirectory,
        "a part of the path is not a folder",
    ),
];

fn message(error: &io::Error) -> String {
    MESSAGES
        .iter()
        .find(|(kind, _)| *kind == error.kind())
        .map_or_else(|| error.to_string(), |(_, text)| String::from(*text))
}

/// Makes a folder. Its parent must exist.
pub fn make_folder(path: &Path) -> Result<(), String> {
    fs::create_dir(path).map_err(|error| message(&error))
}

/// Makes a folder and each missing parent. A folder that exists is not an
/// error.
pub fn make_folder_and_parents(path: &Path) -> Result<(), String> {
    fs::create_dir_all(path).map_err(|error| message(&error))
}

/// Removes an empty folder.
pub fn remove_folder(path: &Path) -> Result<(), String> {
    fs::remove_dir(path).map_err(|error| message(&error))
}

/// Removes a file, or a folder with each file in it.
pub fn remove(path: &Path, removal: Removal) -> Result<(), String> {
    let metadata = match fs::symlink_metadata(path) {
        Ok(metadata) => metadata,
        Err(error) if removal.force && error.kind() == ErrorKind::NotFound => return Ok(()),
        Err(error) => return Err(message(&error)),
    };
    if !metadata.is_dir() {
        return fs::remove_file(path).map_err(|error| message(&error));
    }
    if !removal.recursive {
        return Err(String::from("is a folder"));
    }
    fs::remove_dir_all(path).map_err(|error| message(&error))
}

/// Makes an empty file, or keeps the text of a file that exists. Then it
/// sets the times of the file to now.
pub fn touch(path: &Path) -> Result<(), String> {
    let now = SystemTime::now();
    OpenOptions::new()
        .append(true)
        .create(true)
        .open(path)
        .and_then(|file| file.set_times(FileTimes::new().set_accessed(now).set_modified(now)))
        .map_err(|error| message(&error))
}

fn random_letters(count: usize) -> String {
    let state = RandomState::new();
    let length = u64::try_from(LETTERS.len()).unwrap_or(u64::MAX);
    (0..count)
        .filter_map(|index| {
            let position = usize::try_from(state.hash_one(index) % length).ok()?;
            LETTERS.get(position).map(|&letter| char::from(letter))
        })
        .collect()
}

fn create(path: &Path, kind: Temporary) -> io::Result<()> {
    match kind {
        Temporary::Folder => fs::create_dir(path),
        Temporary::File => OpenOptions::new()
            .write(true)
            .create_new(true)
            .open(path)
            .map(drop),
    }
}

/// Makes a new file or folder from a template whose last characters are at
/// least three `X`, and returns its path. Random letters replace the `X`.
pub fn make_temporary(template: &Path, kind: Temporary) -> Result<PathBuf, String> {
    let text = template.to_string_lossy();
    let stem = text.trim_end_matches('X');
    let count = text.len() - stem.len();
    if count < 3 {
        return Err(String::from(
            "the template needs at least 3 X characters at its end",
        ));
    }
    for _ in 0..TRIES {
        let path = PathBuf::from(format!("{stem}{}", random_letters(count)));
        match create(&path, kind) {
            Ok(()) => return Ok(path),
            Err(error) if error.kind() == ErrorKind::AlreadyExists => {}
            Err(error) => return Err(message(&error)),
        }
    }
    Err(String::from("cannot find a free name"))
}
