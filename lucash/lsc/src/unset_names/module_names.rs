//! The names that the imports of a script give it. An import binds the
//! names that it lists, or its namespace. A module also sets the names of
//! its top-level lines for the file that imports it, as `source` does, and
//! so does each module that it imports. Thus lsc reads the names that each
//! of these modules sets.

use std::{collections::BTreeSet, path::PathBuf};

use lucash_lv::{resolve::ResolvedModule, std_library};

use crate::{
    Script,
    calls::{self, Found},
    commands::is_declaration_file,
    modules::{Import, imports, resolved_module},
};

use super::{
    expression_uses::expression_uses,
    name_uses::{Place, found_uses},
    runs_unseen_code,
};

/// Returns each name that the imports of a program bind or that their
/// modules set, at any depth. Returns `None` if lsc cannot see the names
/// of a module: it cannot read the module, it cannot parse the module or a
/// word, a command substitution, or an arithmetic expression of it, or the
/// module runs `source`, `.`, or `eval`.
pub fn import_names(script: &Script<'_>, found: &Found<'_>) -> Option<BTreeSet<String>> {
    let mut walk = ModuleWalk::default();
    walk.imports(script, found)?;
    Some(walk.names)
}

/// The names that the walk found, and the modules that it read.
#[derive(Default)]
struct ModuleWalk {
    names: BTreeSet<String>,
    visited: BTreeSet<PathBuf>,
}

impl ModuleWalk {
    fn imports(&mut self, script: &Script<'_>, found: &Found<'_>) -> Option<()> {
        for import in imports(found) {
            self.names
                .extend(import.local_names().into_iter().map(str::to_owned));
            self.module(script, &import)?;
        }
        Some(())
    }

    /// Adds the names of a module. A declaration file and a WebAssembly
    /// extension set no names. A standard module imports only parts of the
    /// standard library, so the walk does not follow its imports.
    fn module(&mut self, script: &Script<'_>, import: &Import<'_>) -> Option<()> {
        if is_declaration_file(&import.specifier) {
            return Some(());
        }
        if std_library::is_std(&import.specifier) {
            let name = std_library::module_name(&import.specifier).ok()?;
            let text = std_library::text(name)?;
            let program = parse_module(text)?;
            return self.add(&calls::walk(&program), text);
        }
        let path = match resolved_module(script, &import.specifier).ok()? {
            ResolvedModule::Script(path) => std::fs::canonicalize(&path).unwrap_or(path),
            ResolvedModule::Wasm { .. } => return Some(()),
        };
        if !self.visited.insert(path.clone()) {
            return Some(());
        }
        let text = std::fs::read_to_string(&path).ok()?;
        let program = parse_module(&text)?;
        let found = calls::walk(&program);
        self.add(&found, &text)?;
        let module = Script {
            name: script.name,
            path: &path,
            source: &text,
            floor: script.floor,
            packages: script.packages,
        };
        self.imports(&module, &found)
    }

    /// Adds the names that the parts of a module set, the environment
    /// variables that its typed values read, and the names that its
    /// imports bind. `source` is the text of the module.
    fn add(&mut self, found: &Found<'_>, source: &str) -> Option<()> {
        if runs_unseen_code(found) {
            return None;
        }
        let mut uses = found_uses(found, Place::START);
        uses.extend(expression_uses(found, source));
        if uses.unreadable {
            return None;
        }
        self.names.extend(uses.sets);
        for import in imports(found) {
            self.names
                .extend(import.local_names().into_iter().map(str::to_owned));
        }
        Some(())
    }
}

fn parse_module(text: &str) -> Option<brush_parser::ast::Program> {
    crate::parse(&lucash_syntax::translate(text)).ok()
}
