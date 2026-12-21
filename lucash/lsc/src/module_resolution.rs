//! Resolves script files and extension packages without executing them.

use crate::Script;
use lucash_lv::{
    resolve::{ResolvedModule, Resolver, lock_folder, require_script},
    settings::Settings,
    specifier::is_package,
    std_library,
};
use std::path::{Path, PathBuf};

/// Returns the path of a module. A relative path starts from the directory
/// of the real path of the script that imports it, so a symlink to the
/// script does not move its modules. A package comes from the lockfile of
/// the project of the script and the cache, and from the network only if
/// the mode of the script allows it.
pub fn module_path(script: &Script<'_>, specifier: &str) -> Result<PathBuf, String> {
    match resolved_module(script, specifier)? {
        ResolvedModule::Script(path) => Ok(path),
        ResolvedModule::Wasm { .. } => Err("WebAssembly extension has no script module".to_owned()),
    }
}

/// Resolves a script or validated package extension path.
pub fn resolved_module(script: &Script<'_>, specifier: &str) -> Result<ResolvedModule, String> {
    if std_library::is_std(specifier) {
        let name = std_library::module_name(specifier)?;
        return Err(format!("std:{name} is in the lucash binary, not in a file"));
    }
    let real =
        std::fs::canonicalize(script.path).unwrap_or_else(|_error| script.path.to_path_buf());
    let directory = real.parent().unwrap_or_else(|| Path::new(""));
    if !is_package(specifier) {
        if is_raw_wasm(specifier) {
            return Err("WebAssembly imports require an extension package".to_owned());
        }
        let path = directory.join(specifier);
        if path.is_file() {
            require_script(&path)?;
        }
        return Ok(ResolvedModule::Script(path));
    }
    let settings = Settings {
        mode: script.packages,
        ..Settings::from_process()?
    };
    let lock = lock_folder(directory, &settings);
    Resolver {
        settings: &settings,
        lock: lock.as_deref(),
    }
    .resolve_module(specifier)
}

/// A raw Wasm filename is never a runnable script.
pub fn is_raw_wasm(specifier: &str) -> bool {
    Path::new(specifier)
        .extension()
        .is_some_and(|extension| extension.eq_ignore_ascii_case("wasm"))
}
