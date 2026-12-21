//! The import rule of the strong level: each module that a strong file
//! imports is strict or strong, or has a declaration file.

use std::{io::ErrorKind, path::Path};

use crate::{
    Diagnostic, Level, Script,
    calls::Found,
    commands::is_declaration_file,
    declaration_file, level,
    modules::{self, declaration_name, declaration_path, module_path},
    strong::at_word,
};

/// Returns an error for each import of a module that is not strict or
/// strong and has no valid declaration file, or that lsc cannot read.
pub fn check(script: &Script<'_>, found: &Found<'_>) -> Vec<Diagnostic> {
    modules::imports(found)
        .iter()
        .filter_map(|import| {
            let message = module_problem(script, &import.specifier)?;
            at_word(script.name, import.word, message)
        })
        .collect()
}

/// A package that lsc cannot find has its own error (see the packages
/// module), so it gives no second error here.
/// A declaration file is not a module, and the commands module checks it.
/// A standard module is strong, and lucash checks it before a release.
fn module_problem(script: &Script<'_>, specifier: &str) -> Option<String> {
    if is_declaration_file(specifier) || lucash_lv::std_library::is_std(specifier) {
        return None;
    }
    let module = module_path(script, specifier).ok()?;
    match std::fs::read_to_string(&module) {
        Ok(text) if level(&text) >= Level::Strict => None,
        Ok(text) => declaration_problem(&module, &text, specifier),
        Err(error) if error.kind() == ErrorKind::NotFound => Some(format!(
            "cannot import \"{specifier}\": the file does not exist"
        )),
        Err(error) => Some(format!("cannot import \"{specifier}\": {error}")),
    }
}

/// Checks the declaration file of a module that is not strict or strong.
fn declaration_problem(module: &Path, module_text: &str, specifier: &str) -> Option<String> {
    let Ok(declaration) = std::fs::read_to_string(declaration_path(module)) else {
        return Some(format!(
            "module \"{specifier}\" is not strict or strong; add `# typed: strict` to it"
        ));
    };
    if declaration_file::problems(&declaration, module_text, specifier, module).is_empty() {
        return None;
    }
    Some(format!(
        "declaration file \"{}\" has type errors; run lsc on it",
        declaration_name(specifier)
    ))
}
