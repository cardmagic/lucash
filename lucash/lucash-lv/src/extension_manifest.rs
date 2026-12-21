//! Permissionless WebAssembly manifest validation and bounded file checks.

use std::{collections::BTreeMap, path::Path};

use crate::{
    manifest::{Manifest, parse},
    resolved::Resolved,
    tree,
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

/// Parse only the authenticated manifest bytes.
fn snapshot_manifest(bytes: &[u8]) -> Result<Manifest, String> {
    let text = std::str::from_utf8(bytes).map_err(|_| "extension manifest is not UTF-8")?;
    let manifest = parse(text)?;
    if !manifest.extension {
        return Err(kind_error());
    }
    Ok(manifest)
}

/// A package whose kind or tree changed cannot be reinterpreted as shell.
fn kind_error() -> String {
    "extension manifest disagrees with the cache/lock kind; remove the stale package entry and run lv sync".into()
}

/// Bytes and metadata retained from exactly one bounded checksum pass.
#[derive(Clone, Debug)]
pub struct ExtensionSnapshot {
    pub module_bytes: Vec<u8>,
    pub declaration_bytes: Vec<u8>,
}

/// Hash staged extension bytes and validate their manifest.
pub fn intake_hash(folder: &Path) -> Result<String, String> {
    let snapshot = tree::snapshot_extension(folder)?;
    snapshot_manifest(&snapshot.manifest)?;
    Ok(snapshot.hash)
}

/// The authenticated snapshot, or an ordinary shell manifest with matching kind.
pub fn read_package(
    folder: &Path,
    resolved: &Resolved,
) -> Result<(Manifest, Option<ExtensionSnapshot>), String> {
    if !resolved.extension {
        let manifest = Manifest::read(folder)?;
        if manifest.extension {
            return Err(kind_error());
        }
        return Ok((manifest, None));
    }
    let snapshot = tree::snapshot_extension(folder)?;
    let manifest = snapshot_manifest(&snapshot.manifest)?;
    if snapshot.hash != resolved.hash {
        return Err(format!(
            "extension hash {} differs from locked hash {}",
            snapshot.hash, resolved.hash
        ));
    }
    Ok((
        manifest,
        Some(ExtensionSnapshot {
            module_bytes: snapshot.module,
            declaration_bytes: snapshot.declaration,
        }),
    ))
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
