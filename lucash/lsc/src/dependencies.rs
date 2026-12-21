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

/// Returns the files that the check of a script reads besides the script.
///
/// The list is sorted and without repeats. A file can be missing: the check
/// of the script then depends on its absence. The check reads the names
/// that each module sets, also in a module that another module imports, so
/// each such module is a dependency too.
pub fn dependencies(script: &Script<'_>) -> Vec<PathBuf> {
    let mut files = BTreeSet::new();
    let mut modules = BTreeSet::new();
    add_dependencies(script, &mut files, &mut modules);
    files.into_iter().collect()
}

/// Adds the files of the imports of a script, and then of each module of a
/// script that the walk has not read. `modules` holds the real path of
/// each module that the walk read.
fn add_dependencies(
    script: &Script<'_>,
    files: &mut BTreeSet<PathBuf>,
    modules: &mut BTreeSet<PathBuf>,
) {
    let Ok(program) = crate::parse(&lucash_syntax::translate(script.source)) else {
        return;
    };
    let found = calls::walk(&program);
    let mut next = Vec::new();
    for import in imports(&found) {
        match resolved_module(script, &import.specifier) {
            Ok(ResolvedModule::Script(module)) => {
                files.insert(declaration_path(&module));
                files.insert(module.clone());
                next.push(module);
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
    for module in next {
        add_module(script, &module, (files, modules));
    }
}

/// Adds the dependencies of a module of a script, once.
fn add_module(
    script: &Script<'_>,
    module: &Path,
    (files, modules): (&mut BTreeSet<PathBuf>, &mut BTreeSet<PathBuf>),
) {
    let real = std::fs::canonicalize(module).unwrap_or_else(|_error| module.to_path_buf());
    if !modules.insert(real) {
        return;
    }
    let Ok(source) = std::fs::read_to_string(module) else {
        return;
    };
    let inner = Script {
        name: script.name,
        path: module,
        source: &source,
        floor: script.floor,
        packages: script.packages,
    };
    add_dependencies(&inner, files, modules);
}

/// Returns the lockfile of the project of a script, if it has a project.
fn lockfile(path: &Path) -> Option<PathBuf> {
    let real = std::fs::canonicalize(path).unwrap_or_else(|_error| path.to_path_buf());
    let settings = Settings::from_process().ok()?;
    Some(lock_folder(real.parent()?, &settings)?.join(LOCK_FILE))
}
