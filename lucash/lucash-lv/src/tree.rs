//! The files of a package: the walk, the hash, and the copy.

use std::{fs, io::Read, path::Path};

use crate::extension_manifest::{
    MAX_EXTENSION_BINARY, MAX_EXTENSION_DECLARATION, MAX_EXTENSION_MANIFEST, WASM_DECLARATION,
    WASM_MODULE,
};
use crate::manifest::MANIFEST;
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

/// Files authenticated together with the extension tree digest.
#[derive(Debug)]
pub(crate) struct ExtensionTree {
    pub hash: String,
    pub manifest: Vec<u8>,
    pub module: Vec<u8>,
    pub declaration: Vec<u8>,
}

/// Hash exactly the bytes retained for extension execution and declaration checking.
pub(crate) fn snapshot_extension(root: &Path) -> Result<ExtensionTree, String> {
    let metadata = fs::symlink_metadata(root).map_err(|error| cannot("read", root, &error))?;
    if !metadata.is_dir() {
        return Err("extension root must be a regular directory".into());
    }
    let mut list = Sha256::new();
    let mut remaining = MAX_EXTENSION_TREE;
    let (mut manifest, mut module, mut declaration) = (None, None, None);
    for path in files(root)? {
        let file = root.join(&path);
        let max = match path.as_str() {
            MANIFEST => MAX_EXTENSION_MANIFEST,
            WASM_MODULE => MAX_EXTENSION_BINARY,
            WASM_DECLARATION => MAX_EXTENSION_DECLARATION,
            _ => remaining,
        };
        let bytes = read_regular(&file, max.min(remaining))?;
        remaining -= u64::try_from(bytes.len()).unwrap_or(u64::MAX);
        list.update(format!("{}  {path}\n", sha256::hex(&bytes)).as_bytes());
        match path.as_str() {
            MANIFEST => manifest = Some(bytes),
            WASM_MODULE => module = Some(bytes),
            WASM_DECLARATION => declaration = Some(bytes),
            _ => {}
        }
    }
    Ok(ExtensionTree {
        hash: format!("sha256:{}", list.finish_hex()),
        manifest: manifest.ok_or("extension manifest must be a regular file")?,
        module: module.ok_or("extension mod.wasm must be a regular file")?,
        declaration: declaration.ok_or("extension mod.d.lsh must be a regular file")?,
    })
}

/// Check the opened handle and pathname metadata for regular files and
/// best-effort replacement detection. Unix additionally compares device and
/// inode identity. Stable Windows/WASI APIs lack equivalent file identities;
/// size and timestamp agreement is not proof of identity. The authenticated
/// tree digest, computed from the retained bytes, is the integrity check.
fn read_regular(path: &Path, max: u64) -> Result<Vec<u8>, String> {
    let err = |error| cannot("read", path, &error);
    let before = fs::symlink_metadata(path).map_err(err)?;
    let invalid = || {
        format!(
            "extension file {} must be regular and at most {max} bytes",
            path.display()
        )
    };
    if !before.is_file() || before.len() > max {
        return Err(invalid());
    }
    let file = fs::File::open(path).map_err(err)?;
    let opened = file.metadata().map_err(err)?;
    let after = fs::symlink_metadata(path).map_err(err)?;
    if !opened.is_file()
        || !after.is_file()
        || !metadata_match(&before, &opened)
        || !metadata_match(&opened, &after)
    {
        return Err(invalid());
    }
    let mut bytes = Vec::new();
    file.take(max + 1).read_to_end(&mut bytes).map_err(err)?;
    if u64::try_from(bytes.len()).unwrap_or(u64::MAX) > max {
        return Err(invalid());
    }
    Ok(bytes)
}

#[cfg(unix)]
fn metadata_match(first: &fs::Metadata, second: &fs::Metadata) -> bool {
    use std::os::unix::fs::MetadataExt;
    first.dev() == second.dev() && first.ino() == second.ino()
}

#[cfg(not(unix))]
fn metadata_match(first: &fs::Metadata, second: &fs::Metadata) -> bool {
    first.len() == second.len() && first.modified().ok() == second.modified().ok()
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
