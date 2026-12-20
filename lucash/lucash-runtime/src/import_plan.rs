//! Pure parts of an import: where the module is, and which names it binds.

use std::path::{Path, PathBuf};

/// Returns the path of a module, from the importing file and the specifier.
/// `./` and `../` start from the directory of the importing file, or from
/// the current directory when no file imports.
pub fn resolve(importing_file: &str, specifier: &str) -> Result<PathBuf, String> {
    if !specifier.starts_with("./") && !specifier.starts_with("../") {
        return Err(format!(
            "cannot import \"{specifier}\": an import path starts with ./, ../, gh:, git:, or std:"
        ));
    }
    let directory = Path::new(importing_file)
        .parent()
        .filter(|parent| !parent.as_os_str().is_empty());
    Ok(directory.map_or_else(|| PathBuf::from(specifier), |parent| parent.join(specifier)))
}

/// One name that an import binds: the exported name and the local name.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Binding {
    /// The name that the module exports.
    pub exported: String,
    /// The name in the importing file.
    pub local: String,
}

impl Binding {
    /// Returns a binding of an exported name to a local name.
    pub fn new(exported: &str, local: &str) -> Self {
        Self {
            exported: exported.to_owned(),
            local: local.to_owned(),
        }
    }
}

/// The names that one import binds.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Bindings {
    /// `import { a, b as c }`: the listed names.
    Named(Vec<Binding>),
    /// `import * as name`: each export, as `name.export`.
    Namespace(String),
}

impl Bindings {
    /// Parses the binding words of the import builtin: `named a b:c` or
    /// `namespace name`.
    pub fn parse(kind: &str, words: &[String]) -> Result<Self, String> {
        match (kind, words) {
            ("named", _) => Ok(Self::Named(words.iter().map(|word| named(word)).collect())),
            ("namespace", [name]) => Ok(Self::Namespace(name.clone())),
            _ => Err(format!("unknown import form `{kind}`")),
        }
    }

    /// Returns the bindings for a module with the given exports.
    pub fn for_exports(&self, exports: &[String]) -> Vec<Binding> {
        match self {
            Self::Named(bindings) => bindings.clone(),
            Self::Namespace(name) => exports
                .iter()
                .map(|export| Binding::new(export, &format!("{name}.{export}")))
                .collect(),
        }
    }
}

fn named(word: &str) -> Binding {
    word.split_once(':').map_or_else(
        || Binding::new(word, word),
        |(exported, local)| Binding::new(exported, local),
    )
}
