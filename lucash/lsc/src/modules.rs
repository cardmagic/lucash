//! The modules that a script imports: where they are, what they export,
//! and the names that each import binds.

use std::path::{Path, PathBuf};

use brush_parser::ast::{CommandPrefixOrSuffixItem, SimpleCommand, Word};
use lucash_syntax::{TypedFunction, exports::exports};

use crate::calls::Found;

/// One translated import:
/// `__lucash_import FILE LINE SPECIFIER named|namespace NAME...`.
pub struct Import<'program> {
    /// The command name, for the position of an error.
    pub word: &'program Word,
    /// The path of the module, as the import writes it.
    pub specifier: String,
    kind: String,
    bindings: Vec<String>,
}

/// Returns each import of a program.
pub fn imports<'program>(found: &Found<'program>) -> Vec<Import<'program>> {
    found
        .commands
        .iter()
        .filter_map(|command| import(command))
        .collect()
}

fn import(command: &SimpleCommand) -> Option<Import<'_>> {
    let word = command
        .word_or_name
        .as_ref()
        .filter(|name| name.value == "__lucash_import")?;
    let words: Vec<String> = command
        .suffix
        .iter()
        .flat_map(|suffix| suffix.0.iter())
        .filter_map(|item| match item {
            CommandPrefixOrSuffixItem::Word(argument) => {
                Some(brush_parser::unquote_str(&argument.value))
            }
            CommandPrefixOrSuffixItem::AssignmentWord(..)
            | CommandPrefixOrSuffixItem::IoRedirect(_)
            | CommandPrefixOrSuffixItem::ProcessSubstitution(..) => None,
        })
        .collect();
    let [_file, _line, specifier, kind, bindings @ ..] = words.as_slice() else {
        return None;
    };
    Some(Import {
        word,
        specifier: specifier.clone(),
        kind: kind.clone(),
        bindings: bindings.to_vec(),
    })
}

/// Returns the path of a module, from the directory of the real path of the
/// script that imports it. A symlink to the script does not move its modules.
pub fn module_path(script: &Path, specifier: &str) -> PathBuf {
    let script = std::fs::canonicalize(script).unwrap_or_else(|_error| script.to_path_buf());
    script.parent().map_or_else(
        || PathBuf::from(specifier),
        |directory| directory.join(specifier),
    )
}

/// Returns the name of the declaration file of a module: `hosts.lsh` gives
/// `hosts.d.lsh`.
pub fn declaration_name(module: &str) -> String {
    format!("{}.d.lsh", module.strip_suffix(".lsh").unwrap_or(module))
}

/// Returns the path of the declaration file of a module.
pub fn declaration_path(module: &Path) -> PathBuf {
    PathBuf::from(declaration_name(&module.to_string_lossy()))
}

/// Returns the typed functions that the imports of a program bind, each
/// with its name in the program. A declaration file agrees with its module,
/// so the signatures come from the module.
pub fn imported_functions(script: &Path, found: &Found<'_>) -> Vec<TypedFunction> {
    imports(found)
        .iter()
        .flat_map(|import| import.functions(script))
        .collect()
}

impl Import<'_> {
    fn functions(&self, script: &Path) -> Vec<TypedFunction> {
        let module = std::fs::read_to_string(module_path(script, &self.specifier));
        let exported: Vec<TypedFunction> = exports(&module.unwrap_or_default())
            .into_iter()
            .filter_map(|export| export.function)
            .collect();
        if self.kind == "namespace" {
            let namespace = self.bindings.first().map_or("", String::as_str);
            return exported
                .into_iter()
                .map(|function| TypedFunction {
                    name: format!("{namespace}.{}", function.name),
                    ..function
                })
                .collect();
        }
        self.bindings
            .iter()
            .filter_map(|binding| {
                let (name, local) = binding.split_once(':').unwrap_or((binding, binding));
                let function = exported.iter().find(|function| function.name == name)?;
                Some(TypedFunction {
                    name: local.to_owned(),
                    parameter_types: function.parameter_types.clone(),
                })
            })
            .collect()
    }
}
