//! The checks of a declaration file, such as `hosts.d.lsh` for the module
//! `hosts.lsh`: each line is a declaration, and each declaration agrees
//! with the module.

use std::path::{Path, PathBuf};

use lucash_syntax::exports::{Export, declarations, exports};

use crate::{
    Diagnostic, Script,
    aliases::{Aliases, own_aliases},
};

const SUFFIX: &str = ".d.lsh";

/// Returns `true` for the path of a declaration file.
pub fn is_declaration_file(path: &Path) -> bool {
    path.to_string_lossy().ends_with(SUFFIX)
}

/// Returns the errors in a declaration file. A file that declares only
/// commands needs no module.
pub fn check(script: &Script<'_>) -> Vec<Diagnostic> {
    let module = module_name(script.name);
    let path = PathBuf::from(module_name(&script.path.to_string_lossy()));
    let declares_exports = declarations(script.source).is_ok_and(|declared| !declared.is_empty());
    let module_text = match std::fs::read_to_string(path) {
        Ok(text) => text,
        Err(_error) if !declares_exports => String::new(),
        Err(_error) => {
            let message = format!("the module {module} does not exist");
            return vec![Diagnostic::in_file(script.name, message)];
        }
    };
    problems(script.source, &module_text, &module)
        .into_iter()
        .map(|(line, message)| Diagnostic::at(script.name, line, 1, message))
        .collect()
}

/// Returns each problem of a declaration file, with its line. `module` is
/// the text of the module.
pub fn problems(declaration: &str, module: &str, module_name: &str) -> Vec<(usize, String)> {
    let declared = match declarations(declaration) {
        Ok(declared) => declared,
        Err(lines) => {
            let message = "this line is not a declaration; a declaration has no body and no value";
            return lines
                .into_iter()
                .map(|line| (line, message.to_owned()))
                .collect();
        }
    };
    let exported = exports(module);
    let sides = Sides {
        module: own_aliases(module).0,
        here: own_aliases(declaration).0,
        module_name,
    };
    declared
        .iter()
        .filter_map(|(line, export)| {
            sides
                .disagreement(export, &exported)
                .map(|message| (*line, message))
        })
        .collect()
}

/// The aliases of the module and of the declaration file, so that the two
/// files compare resolved types.
struct Sides<'module> {
    module: Aliases,
    here: Aliases,
    module_name: &'module str,
}

impl Sides<'_> {
    fn disagreement(&self, declared: &Export, exported: &[Export]) -> Option<String> {
        let module_name = self.module_name;
        let Some(export) = exported.iter().find(|export| export.name == declared.name) else {
            return Some(format!(
                "the module {module_name} does not export `{}`",
                declared.name
            ));
        };
        if declared.alias.is_some() {
            return self.alias_disagreement(&declared.name, export);
        }
        let (Some(in_module), Some(here)) = (&export.function, &declared.function) else {
            return None;
        };
        let module_types = canonical(&self.module, &in_module.parameter_types);
        let here_types = canonical(&self.here, &here.parameter_types);
        (module_types != here_types).then(|| {
            format!(
                "`{}` has the parameter types ({}) in {module_name}, but ({}) here",
                declared.name,
                module_types.join(", "),
                here_types.join(", ")
            )
        })
    }

    fn alias_disagreement(&self, name: &str, export: &Export) -> Option<String> {
        let module_name = self.module_name;
        if export.alias.is_none() {
            return Some(format!("`{name}` is not a type alias in {module_name}"));
        }
        let in_module = self.module.canonical(name);
        let here = self.here.canonical(name);
        (in_module != here)
            .then(|| format!("`{name}` is the type {in_module} in {module_name}, but {here} here"))
    }
}

fn canonical(aliases: &Aliases, types: &[String]) -> Vec<String> {
    types.iter().map(|text| aliases.canonical(text)).collect()
}

/// Returns the name of the module of a declaration file: `hosts.d.lsh`
/// gives `hosts.lsh`.
fn module_name(declaration_name: &str) -> String {
    format!(
        "{}.lsh",
        declaration_name
            .strip_suffix(SUFFIX)
            .unwrap_or(declaration_name)
    )
}
