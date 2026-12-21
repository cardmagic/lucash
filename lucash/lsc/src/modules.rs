//! The modules that a script imports: where they are, what they export,
//! and the names that each import binds.

use std::{
    collections::BTreeSet,
    path::{Path, PathBuf},
};

use brush_parser::ast::{CommandPrefixOrSuffixItem, SimpleCommand, Word};
use lucash_lv::{
    resolve::{Resolver, lock_folder},
    settings::Settings,
    specifier::is_package,
    std_library,
};
use lucash_syntax::{
    TypedFunction,
    contract::{self, Contract, ContractParameter},
    exports::exports,
};

use crate::{Script, calls::Found};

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

/// Returns the path of a module. A relative path starts from the directory
/// of the real path of the script that imports it, so a symlink to the
/// script does not move its modules. A package comes from the lockfile of
/// the project of the script and the cache, and from the network only if
/// the mode of the script allows it.
pub fn module_path(script: &Script<'_>, specifier: &str) -> Result<PathBuf, String> {
    if std_library::is_std(specifier) {
        let name = std_library::module_name(specifier)?;
        return Err(format!("std:{name} is in the lucash binary, not in a file"));
    }
    let real =
        std::fs::canonicalize(script.path).unwrap_or_else(|_error| script.path.to_path_buf());
    let directory = real.parent().unwrap_or_else(|| Path::new(""));
    if !is_package(specifier) {
        return Ok(directory.join(specifier));
    }
    let settings = Settings {
        mode: script.packages,
        ..Settings::from_process()?
    };
    let lock = lock_folder(directory, &settings);
    Resolver {
        settings: &settings,
        lock: lock.as_deref(),
    }
    .module(specifier)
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
pub fn imported_functions(script: &Script<'_>, found: &Found<'_>) -> Vec<TypedFunction> {
    imports(found)
        .iter()
        .flat_map(|import| import.functions(script))
        .collect()
}

/// A contract of a module that an import binds, with the file of the module.
pub type ImportedContract = (Contract, String);

/// Returns the contracts of the typed functions that the imports of a
/// program bind, each with its name in the program, its parameter types
/// resolved in the aliases of the module, and the file of the module.
pub fn imported_contracts(script: &Script<'_>, found: &Found<'_>) -> Vec<ImportedContract> {
    imports(found)
        .iter()
        .flat_map(|import| {
            let file = import.file(script);
            import
                .contracts(script)
                .into_iter()
                .map(move |contract| (contract, file.clone()))
        })
        .collect()
}

impl Import<'_> {
    /// Returns `true` if the import binds names: a list or a namespace.
    pub fn binds_names(&self) -> bool {
        self.kind == "namespace" || !self.bindings.is_empty()
    }

    fn functions(&self, script: &Script<'_>) -> Vec<TypedFunction> {
        let module = self.module_text(script);
        let aliases = crate::aliases::module_aliases(script, self);
        let exported: Vec<TypedFunction> = exports(&module)
            .into_iter()
            .filter_map(|export| export.function)
            .map(|function| TypedFunction {
                parameter_types: function
                    .parameter_types
                    .iter()
                    .map(|text| aliases.canonical(text))
                    .collect(),
                ..function
            })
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
                    ..function.clone()
                })
            })
            .collect()
    }

    fn contracts(&self, script: &Script<'_>) -> Vec<Contract> {
        let module = self.module_text(script);
        let aliases = crate::aliases::module_aliases(script, self);
        let functions: BTreeSet<String> = exports(&module)
            .into_iter()
            .filter_map(|export| export.function)
            .map(|function| function.name)
            .collect();
        let declared: Vec<Contract> = contract::contracts(&module)
            .into_iter()
            .filter(|contract| contract.translates() && functions.contains(&contract.name))
            .map(|contract| in_aliases(&aliases, contract))
            .collect();
        self.bind_contracts(declared)
    }

    /// Returns the file of the module, as the runtime shows it in errors.
    fn file(&self, script: &Script<'_>) -> String {
        module_path(script, &self.specifier).map_or_else(
            |_error| self.specifier.clone(),
            |path| {
                std::fs::canonicalize(&path)
                    .unwrap_or(path)
                    .to_string_lossy()
                    .into_owned()
            },
        )
    }

    fn bind_contracts(&self, declared: Vec<Contract>) -> Vec<Contract> {
        if self.kind == "namespace" {
            let namespace = self.bindings.first().map_or("", String::as_str);
            return declared
                .into_iter()
                .map(|contract| Contract {
                    name: format!("{namespace}.{}", contract.name),
                    ..contract
                })
                .collect();
        }
        self.bindings
            .iter()
            .filter_map(|binding| {
                let (name, local) = binding.split_once(':').unwrap_or((binding, binding));
                let contract = declared.iter().find(|contract| contract.name == name)?;
                Some(Contract {
                    name: local.to_owned(),
                    ..contract.clone()
                })
            })
            .collect()
    }
}

/// Returns the contract with each parameter type resolved through the
/// aliases of the module.
pub fn in_aliases(aliases: &crate::aliases::Aliases, contract: Contract) -> Contract {
    let parameters = contract
        .parameters
        .into_iter()
        .map(|parameter| ContractParameter {
            type_name: aliases.canonical(&parameter.type_name),
            ..parameter
        })
        .collect();
    Contract {
        parameters,
        ..contract
    }
}

impl Import<'_> {
    /// Returns each name that the import binds, as the module exports it
    /// and as the program names it. `exported` lists the exports of the
    /// module, which a namespace import binds as `namespace.name`.
    pub fn names(&self, exported: &[String]) -> Vec<(String, String)> {
        if self.kind == "namespace" {
            let namespace = self.bindings.first().map_or("", String::as_str);
            return exported
                .iter()
                .map(|name| (name.clone(), format!("{namespace}.{name}")))
                .collect();
        }
        self.bindings
            .iter()
            .map(|binding| {
                let (name, local) = binding.split_once(':').unwrap_or((binding, binding));
                (name.to_owned(), local.to_owned())
            })
            .collect()
    }

    /// Returns the text of the module, or empty text if lsc cannot read it.
    /// lsc reads a standard module from the binary, and never writes it.
    pub fn module_text(&self, script: &Script<'_>) -> String {
        if std_library::is_std(&self.specifier) {
            return std_library::module_name(&self.specifier)
                .ok()
                .and_then(std_library::text)
                .unwrap_or_default()
                .to_owned();
        }
        module_path(script, &self.specifier)
            .and_then(|path| std::fs::read_to_string(path).map_err(|error| error.to_string()))
            .unwrap_or_default()
    }
}
