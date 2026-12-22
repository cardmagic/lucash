//! The modules that a script imports: where they are, what they export,
//! and the names that each import binds.

use std::{
    collections::BTreeSet,
    path::{Path, PathBuf},
};

use brush_parser::ast::{CommandPrefixOrSuffixItem, SimpleCommand, Word};
use lucash_lv::std_library;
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

pub use crate::module_resolution::{module_path, resolved_module};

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

    /// Returns each name that the import binds in the program: the name
    /// of a namespace, or the local name of each listed export.
    pub fn local_names(&self) -> Vec<&str> {
        if self.kind == "namespace" {
            return self
                .bindings
                .first()
                .map(String::as_str)
                .into_iter()
                .collect();
        }
        self.bindings
            .iter()
            .map(|binding| {
                binding
                    .split_once(':')
                    .map_or(binding.as_str(), |(_name, local)| local)
            })
            .collect()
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
    pub fn module_text(&self, script: &Script<'_>) -> String {
        self.module_source(script).unwrap_or_default()
    }

    /// Returns the text of the module, or `None` if lsc cannot read it.
    /// lsc reads a standard module from the binary, and never writes it.
    pub fn module_source(&self, script: &Script<'_>) -> Option<String> {
        if std_library::is_std(&self.specifier) {
            return std_library::module_name(&self.specifier)
                .ok()
                .and_then(std_library::text)
                .map(str::to_owned);
        }
        let path = module_path(script, &self.specifier).ok()?;
        std::fs::read_to_string(path).ok()
    }
}
