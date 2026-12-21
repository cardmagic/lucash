//! Package imports: each `gh:` or `git:` import that lsc cannot resolve
//! from the lockfile and the cache is an error at the import, and so is a
//! `std:` import of a module that lucash does not have.

use lucash_lv::{specifier::is_package, std_library};

use crate::{
    Diagnostic, Script,
    calls::Found,
    modules::{imports, resolved_module},
    strong::at_word,
};

/// Returns an error for each package import that lsc cannot resolve.
pub fn check(script: &Script<'_>, found: &Found<'_>) -> Vec<Diagnostic> {
    imports(found)
        .iter()
        .filter(|import| {
            is_package(&import.specifier)
                || std_library::is_std(&import.specifier)
                || crate::module_resolution::is_raw_wasm(&import.specifier)
        })
        .filter_map(|import| {
            let reason = problem(script, &import.specifier)?;
            let message = format!("cannot import \"{}\": {reason}", import.specifier);
            at_word(script.name, import.word, message)
        })
        .collect()
}

fn problem(script: &Script<'_>, specifier: &str) -> Option<String> {
    if std_library::is_std(specifier) {
        return std_library::module_name(specifier).err();
    }
    resolved_module(script, specifier).err()
}
