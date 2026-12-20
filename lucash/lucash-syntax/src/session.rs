//! The return types and the parameters of the typed functions that the
//! programs of this process define.
//!
//! The runtime reads the return types to convert the output of a call in an
//! expression, and the parameters for a signature lookup.

use std::{
    collections::BTreeMap,
    path::Path,
    sync::{Mutex, PoisonError},
};

static RETURN_TYPES: Mutex<BTreeMap<String, String>> = Mutex::new(BTreeMap::new());

/// The parameters of each typed function, by the source that defines it and
/// its name. The source is the canonical path of a script file, or empty
/// text for a program without a file.
static SIGNATURES: Mutex<BTreeMap<(String, String), Vec<ParameterRecord>>> =
    Mutex::new(BTreeMap::new());

/// One parameter of a typed function, as a signature lookup reports it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ParameterRecord {
    /// The name of the parameter.
    pub name: String,
    /// The canonical text of the type.
    pub type_text: String,
    /// How the parameter gets its argument: `required`, `default`,
    /// `optional`, `rest`, or `block`.
    pub kind: &'static str,
    /// The text of the default value as the signature writes it, or empty
    /// text.
    pub default: String,
}

/// Keeps the return type of each typed function in a program. A later
/// program can define a function again and give it a new type.
pub fn record_return_types(source: &str) {
    RETURN_TYPES
        .lock()
        .unwrap_or_else(PoisonError::into_inner)
        .extend(crate::return_types(source));
}

/// Keeps the parameters of each typed function of a program.
///
/// The key has the file of the program: its canonical path, or `None` for
/// a program without a file. Thus two files can each define a function
/// with the same name.
pub fn record_signatures(file: Option<&Path>, source: &str) {
    let key = source_key(file);
    SIGNATURES
        .lock()
        .unwrap_or_else(PoisonError::into_inner)
        .extend(
            crate::signatures(source)
                .into_iter()
                .map(|(name, parameters)| ((key.clone(), name), parameters)),
        );
}

/// Returns the key of a source: the text of its path, or empty text.
pub fn source_key(file: Option<&Path>) -> String {
    file.map(|path| path.to_string_lossy().into_owned())
        .unwrap_or_default()
}

/// Returns the return type of a typed function that a program of this
/// process defines: its text, or empty text if the signature has none.
/// Returns `None` for a function without a typed signature.
pub fn return_type(name: &str) -> Option<String> {
    let types = RETURN_TYPES.lock().unwrap_or_else(PoisonError::into_inner);
    types.get(name).cloned()
}

/// Returns the parameters of a typed function that a source defines, or
/// `None` for a function without a typed signature there.
pub fn signature_in(source: &str, name: &str) -> Option<Vec<ParameterRecord>> {
    let signatures = SIGNATURES.lock().unwrap_or_else(PoisonError::into_inner);
    signatures
        .get(&(source.to_owned(), name.to_owned()))
        .cloned()
}
