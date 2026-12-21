//! Permissionless WebAssembly manifest validation and bounded file checks.

use std::{
    collections::BTreeMap,
    io::Read,
    path::{Path, PathBuf},
};

use crate::{
    manifest::{MANIFEST, Manifest, parse},
    resolved::Resolved,
    tree::{self, cannot},
};

/// The only supported extension module filename.
pub const WASM_MODULE: &str = "mod.wasm";
/// The paired signature-only declarations file.
pub const WASM_DECLARATION: &str = "mod.d.lsh";
/// Extension manifest size limit.
pub const MAX_EXTENSION_MANIFEST: u64 = 1024 * 1024;
/// Extension binary size limit.
pub const MAX_EXTENSION_BINARY: u64 = 1024 * 1024;
/// Extension declaration size limit.
pub const MAX_EXTENSION_DECLARATION: u64 = 64 * 1024;

impl Manifest {
    /// Reads a binary extension manifest through a bounded, regular-file path.
    pub fn read_extension(folder: &Path) -> Result<Self, String> {
        let path = folder.join(MANIFEST);
        checked_file(&path, MAX_EXTENSION_MANIFEST)?;
        let mut bytes = Vec::new();
        std::fs::File::open(&path)
            .map_err(|error| cannot("read", &path, &error))?
            .take(MAX_EXTENSION_MANIFEST + 1)
            .read_to_end(&mut bytes)
            .map_err(|error| cannot("read", &path, &error))?;
        if u64::try_from(bytes.len()).unwrap_or(u64::MAX) > MAX_EXTENSION_MANIFEST {
            return Err("extension manifest exceeds 1 MiB".into());
        }
        let text = std::str::from_utf8(&bytes).map_err(|_| "extension manifest is not UTF-8")?;
        parse(text).map_err(|message| format!("{}: {message}", path.display()))
    }
}

/// Validate the exact regular extension files without following symlinks.
pub fn extension_files(folder: &Path) -> Result<(PathBuf, PathBuf), String> {
    let root = std::fs::symlink_metadata(folder).map_err(|error| cannot("read", folder, &error))?;
    if !root.is_dir() {
        return Err(format!(
            "extension folder {} must be a regular directory",
            folder.display()
        ));
    }
    checked_file(&folder.join(MANIFEST), MAX_EXTENSION_MANIFEST)?;
    let module = folder.join(WASM_MODULE);
    let declaration = folder.join(WASM_DECLARATION);
    checked_file(&module, MAX_EXTENSION_BINARY)?;
    checked_file(&declaration, MAX_EXTENSION_DECLARATION)?;
    Ok((module, declaration))
}

/// Require a regular file with a bounded size.
fn checked_file(path: &Path, max: u64) -> Result<(), String> {
    let metadata = std::fs::symlink_metadata(path).map_err(|error| cannot("read", path, &error))?;
    if !metadata.is_file() || metadata.len() > max {
        return Err(format!(
            "extension file {} must be regular and at most {max} bytes",
            path.display()
        ));
    }
    Ok(())
}

/// Accept only the exact permissionless extension manifest contract.
pub fn parse_extension(
    table: &toml::Table,
    main: Option<&str>,
    bin: &BTreeMap<String, String>,
) -> Result<bool, String> {
    let Some(value) = table.get("extension") else {
        if main.is_some_and(|name| {
            Path::new(name)
                .extension()
                .is_some_and(|suffix| suffix.eq_ignore_ascii_case("wasm"))
        }) {
            return Err("WebAssembly main requires an [extension] manifest".into());
        }
        return Ok(false);
    };
    let section = value.as_table().ok_or("[extension] must be a table")?;
    if section.len() != 3
        || section.get("abi").and_then(toml::Value::as_str) != Some("lucash-v1")
        || section.get("backend").and_then(toml::Value::as_str) != Some("wasm")
        || !section
            .get("permissions")
            .and_then(toml::Value::as_table)
            .is_some_and(toml::Table::is_empty)
    {
        return Err(
            "extension requires abi = 'lucash-v1', backend = 'wasm', and permissions = {} only"
                .into(),
        );
    }
    if main != Some(WASM_MODULE)
        || !bin.is_empty()
        || table
            .get("bin")
            .is_some_and(|commands| !commands.as_table().is_some_and(toml::Table::is_empty))
    {
        return Err("extension requires main = 'mod.wasm' and no [bin] commands".into());
    }
    Ok(true)
}

/// A marked cache or vendor package must retain its original kind and complete hashed tree.
pub fn verify_extension(folder: &Path, resolved: &Resolved) -> Result<(), String> {
    if !resolved.extension {
        return Ok(());
    }
    extension_files(folder)?;
    if !Manifest::read_extension(folder)?.extension {
        return Err("extension manifest disagrees with the cache/lock kind; remove the stale package entry and run lv sync".into());
    }
    let actual = tree::hash_extension(folder)?;
    if actual != resolved.hash {
        return Err(format!(
            "extension hash {actual} differs from locked hash {}",
            resolved.hash
        ));
    }
    Ok(())
}
