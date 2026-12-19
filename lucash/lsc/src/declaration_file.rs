//! The checks of a declaration file, such as `hosts.d.lsh` for the module
//! `hosts.lsh`: each line is a declaration, and each declaration agrees
//! with the module.

use std::path::{Path, PathBuf};

use lucash_syntax::exports::{Export, declarations, exports};

use crate::{Diagnostic, Script};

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
    declared
        .iter()
        .filter_map(|(line, export)| {
            disagreement(export, &exported, module_name).map(|message| (*line, message))
        })
        .collect()
}

fn disagreement(declared: &Export, exported: &[Export], module_name: &str) -> Option<String> {
    let Some(export) = exported.iter().find(|export| export.name == declared.name) else {
        return Some(format!(
            "the module {module_name} does not export `{}`",
            declared.name
        ));
    };
    let (Some(in_module), Some(here)) = (&export.function, &declared.function) else {
        return None;
    };
    if in_module.parameter_types == here.parameter_types {
        return None;
    }
    Some(format!(
        "`{}` has the parameter types ({}) in {module_name}, but ({}) here",
        declared.name,
        in_module.parameter_types.join(", "),
        here.parameter_types.join(", ")
    ))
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
