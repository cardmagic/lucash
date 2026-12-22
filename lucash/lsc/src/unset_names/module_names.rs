//! The names that the imports of a script give it. An import binds the
//! names that it lists, or its namespace. A module also sets the names of
//! its top-level lines for the file that imports it, as `source` does, and
//! so does each module that it imports. Thus lsc reads the names that each
//! of these modules sets.

use std::{
    collections::BTreeSet,
    path::{Path, PathBuf},
};

use brush_parser::ast::Program;
use lucash_lv::{resolve::ResolvedModule, std_library};

use crate::{
    Script,
    calls::{self, Found, LastPipe},
    commands::is_declaration_file,
    modules::{Import, imports, resolved_module},
};

use super::{
    expression_uses::expression_uses,
    name_uses::{Place, program_uses},
    sets_lastpipe,
};

/// Returns each name that the imports of a program bind or that their
/// modules set, at any depth. Returns `None` if lsc cannot see the names
/// of a module: it cannot read the module, it cannot parse the module or a
/// word, a command substitution, or an arithmetic expression of it, or the
/// module runs `source`, `.`, or `eval`.
pub fn import_names(script: &Script<'_>, found: &Found<'_>) -> Option<Imported> {
    let mut walk = ModuleWalk::default();
    walk.imports(script, found)?;
    Some(Imported {
        names: walk.names,
        pipeline: walk.pipeline,
    })
}

/// The names that the imports of a script give it, and where the last
/// command of a pipeline runs because of its modules.
pub struct Imported {
    /// Each name that an import binds or that a module sets.
    pub names: BTreeSet<String>,
    /// `Shell` if a module runs `shopt` with `lastpipe`, or with an
    /// argument that an expansion builds. The option is global, so it can
    /// change the pipelines of the file that imports the module.
    pub pipeline: LastPipe,
}

/// The names that the walk found, and the modules that it read.
#[derive(Default)]
struct ModuleWalk {
    names: BTreeSet<String>,
    visited: BTreeSet<PathBuf>,
    pipeline: LastPipe,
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
    /// extension set no names.
    fn module(&mut self, script: &Script<'_>, import: &Import<'_>) -> Option<()> {
        if is_declaration_file(&import.specifier) {
            return Some(());
        }
        if std_library::is_std(&import.specifier) {
            let name = std_library::module_name(&import.specifier).ok()?;
            return self.std_module(&format!("{name}.lsh"));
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
        self.add((&program, &found), &text)?;
        let module = Script {
            name: script.name,
            path: &path,
            source: &text,
            floor: script.floor,
            packages: script.packages,
        };
        self.imports(&module, &found)
    }

    /// Adds the names of a file of the standard library, such as
    /// `cli.lsh`, and of each file that it imports. lsc reads these files
    /// from its binary, so an import in one of them names another file of
    /// the standard library, such as `./cli/state.lsh`.
    fn std_module(&mut self, file: &str) -> Option<()> {
        if !self.visited.insert(Path::new("std:").join(file)) {
            return Some(());
        }
        let text = std_library::text(file.strip_suffix(".lsh")?)?;
        let program = parse_module(text)?;
        let found = calls::walk(&program);
        self.add((&program, &found), text)?;
        for import in imports(&found) {
            self.std_module(&std_file(file, &import.specifier)?)?;
        }
        Some(())
    }

    /// Adds the names that the parts of a module set, the environment
    /// variables that its typed values read, and the names that its
    /// imports bind. `source` is the text of the module. The last command
    /// of each pipeline of a module counts as a command of the module,
    /// because the module can set `lastpipe`, and an extra name gives no
    /// false error.
    fn add(&mut self, (program, found): (&Program, &Found<'_>), source: &str) -> Option<()> {
        if sets_lastpipe(found) {
            self.pipeline = LastPipe::Shell;
        }
        let mut uses = program_uses(program, Place::START, LastPipe::Shell);
        uses.extend(expression_uses(found, source, LastPipe::Shell));
        if uses.unreadable || uses.unseen {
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

/// Returns the file of the standard library that an import in `file`
/// names: a `std:` module, or a path relative to the folder of `file`.
fn std_file(file: &str, specifier: &str) -> Option<String> {
    if std_library::is_std(specifier) {
        let name = std_library::module_name(specifier).ok()?;
        return Some(format!("{name}.lsh"));
    }
    let mut parts: Vec<&str> = file.split('/').collect();
    parts.pop();
    for part in specifier.split('/') {
        match part {
            "." | "" => {}
            ".." => {
                parts.pop()?;
            }
            other => parts.push(other),
        }
    }
    Some(parts.join("/"))
}

fn parse_module(text: &str) -> Option<Program> {
    crate::parse(&lucash_syntax::translate(text)).ok()
}
