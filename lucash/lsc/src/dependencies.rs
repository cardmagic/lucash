//! The files that the check of a script reads besides the script: each
//! module that it imports, the declaration file of each module, and the
//! manifest of each WASM extension, and the lockfile of the project of a
//! script with a package import. The cache of
//! the gate keeps the sha256 of each of these files.

use std::{
    collections::BTreeSet,
    path::{Path, PathBuf},
};

use lucash_lv::{
    lockfile::LOCK_FILE,
    resolve::{ResolvedModule, lock_folder},
    settings::Settings,
    specifier::is_package,
};

use crate::{
    Script, calls,
    modules::{declaration_path, imports, resolved_module},
};

/// Returns the files that the check of a script reads besides the script,
/// sorted and without repeats. A file can be missing: the check of the
/// script then depends on its absence.
pub fn dependencies(script: &Script<'_>) -> Vec<PathBuf> {
    let Ok(program) = crate::parse(&lucash_syntax::translate(script.source)) else {
        return Vec::new();
    };
    let found = calls::walk(&program);
    let mut files = BTreeSet::new();
    for import in imports(&found) {
        match resolved_module(script, &import.specifier) {
            Ok(ResolvedModule::Script(module)) => {
                files.insert(declaration_path(&module));
                files.insert(module);
            }
            Ok(ResolvedModule::Wasm {
                module,
                declaration,
                manifest,
                ..
            }) => {
                files.insert(module);
                files.insert(declaration);
                files.insert(manifest);
            }
            Err(_) => {}
        }
        if is_package(&import.specifier) {
            files.extend(lockfile(script.path));
        }
    }
    files.into_iter().collect()
}

/// Returns the lockfile of the project of a script, if it has a project.
fn lockfile(path: &Path) -> Option<PathBuf> {
    let real = std::fs::canonicalize(path).unwrap_or_else(|_error| path.to_path_buf());
    let settings = Settings::from_process().ok()?;
    Some(lock_folder(real.parent()?, &settings)?.join(LOCK_FILE))
}
