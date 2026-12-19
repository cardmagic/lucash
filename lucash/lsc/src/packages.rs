//! Package imports: each `gh:` or `git:` import that lsc cannot resolve
//! from the lockfile and the cache is an error at the import.

use lucash_lv::specifier::is_package;

use crate::{
    Diagnostic, Script,
    calls::Found,
    modules::{imports, module_path},
    strong::at_word,
};

/// Returns an error for each package import that lsc cannot resolve.
pub fn check(script: &Script<'_>, found: &Found<'_>) -> Vec<Diagnostic> {
    imports(found)
        .iter()
        .filter(|import| is_package(&import.specifier))
        .filter_map(|import| {
            let reason = module_path(script, &import.specifier).err()?;
            let message = format!("cannot import \"{}\": {reason}", import.specifier);
            at_word(script.name, import.word, message)
        })
        .collect()
}
