//! The files of a package: the walk, the hash, and the copy.

use std::{fs, io::Read, path::Path};

use crate::sha256::{self, Sha256};

/// Returns the regular files under `root`, as paths with `/` from `root`,
/// in byte order. A `.git` folder, a symlink, and each other special file
/// are not part of the tree.
pub fn files(root: &Path) -> Result<Vec<String>, String> {
    let mut found = Vec::new();
    let mut folders = vec![String::new()];
    while let Some(folder) = folders.pop() {
        let path = if folder.is_empty() {
            root.to_path_buf()
        } else {
            root.join(&folder)
        };
        for (name, kind) in entries(&path)? {
            let relative = if folder.is_empty() {
                name.clone()
            } else {
                format!("{folder}/{name}")
            };
            match kind {
                Kind::Folder if name != ".git" => folders.push(relative),
                Kind::File => found.push(relative),
                Kind::Folder | Kind::Other => {}
            }
        }
    }
    found.sort();
    Ok(found)
}

/// Returns the hash of a tree, such as `sha256:19bf…`.
///
/// The hex digits are the sha256 of a list with one line per file, in the
/// order of [`files`]. A line is the sha256 of the file, two spaces, the
/// path, and a newline, as `sha256sum` prints it.
pub fn hash(root: &Path) -> Result<String, String> {
    let mut list = Sha256::new();
    for path in files(root)? {
        let bytes = fs::read(root.join(&path))
            .map_err(|error| cannot("read", &root.join(&path), &error))?;
        list.update(format!("{}  {path}\n", sha256::hex(&bytes)).as_bytes());
    }
    Ok(format!("sha256:{}", list.finish_hex()))
}

/// Maximum regular file bytes covered by a permissionless extension package.
pub const MAX_EXTENSION_TREE: u64 = 64 * 1024 * 1024;

/// Hash a tree exactly like [hash], refusing an oversized package rather than
/// allocating unbounded file contents when resolving a binary extension.
pub fn hash_extension(root: &Path) -> Result<String, String> {
    let mut list = Sha256::new();
    let mut remaining = MAX_EXTENSION_TREE;
    for path in files(root)? {
        let file = root.join(&path);
        let mut bytes = Vec::new();
        fs::File::open(&file)
            .map_err(|error| cannot("read", &file, &error))?
            .take(remaining + 1)
            .read_to_end(&mut bytes)
            .map_err(|error| cannot("read", &file, &error))?;
        let size = u64::try_from(bytes.len()).unwrap_or(u64::MAX);
        if size > remaining {
            return Err("extension package exceeds 64 MiB of regular file data".into());
        }
        remaining -= size;
        list.update(format!("{}  {path}\n", sha256::hex(&bytes)).as_bytes());
    }
    Ok(format!("sha256:{}", list.finish_hex()))
}

/// Copies the files of a tree into a new folder.
pub fn copy(from: &Path, to: &Path) -> Result<(), String> {
    fs::create_dir_all(to).map_err(|error| cannot("write", to, &error))?;
    for path in files(from)? {
        let target = to.join(&path);
        if let Some(parent) = target.parent() {
            fs::create_dir_all(parent).map_err(|error| cannot("write", parent, &error))?;
        }
        fs::copy(from.join(&path), &target).map_err(|error| cannot("write", &target, &error))?;
    }
    Ok(())
}

/// Returns the message of an error with a file.
pub fn cannot(action: &str, path: &Path, error: &std::io::Error) -> String {
    format!("cannot {action} {}: {error}", path.display())
}

enum Kind {
    Folder,
    File,
    Other,
}

fn entries(folder: &Path) -> Result<Vec<(String, Kind)>, String> {
    let read = |error| cannot("read", folder, &error);
    let mut entries = Vec::new();
    for entry in fs::read_dir(folder).map_err(read)? {
        let entry = entry.map_err(read)?;
        let kind = entry.file_type().map_err(read)?;
        let name = entry
            .file_name()
            .into_string()
            .map_err(|_name| format!("{}: a file name is not UTF-8", folder.display()))?;
        let kind = if kind.is_dir() {
            Kind::Folder
        } else if kind.is_file() {
            Kind::File
        } else {
            Kind::Other
        };
        entries.push((name, kind));
    }
    Ok(entries)
}
