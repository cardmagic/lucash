//! The return types and the parameters of the typed functions that the
//! programs of this process define.
//!
//! The runtime reads the return types to convert the output of a call in an
//! expression, and the parameters for a signature lookup.

use std::{
    collections::BTreeMap,
    sync::{Mutex, PoisonError},
};

static RETURN_TYPES: Mutex<BTreeMap<String, String>> = Mutex::new(BTreeMap::new());

static SIGNATURES: Mutex<BTreeMap<String, Vec<ParameterRecord>>> = Mutex::new(BTreeMap::new());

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

/// Keeps the return type and the parameters of each typed function in a
/// program. A later program can define a function again and give it a new
/// signature.
pub fn record_return_types(source: &str) {
    RETURN_TYPES
        .lock()
        .unwrap_or_else(PoisonError::into_inner)
        .extend(crate::return_types(source));
    SIGNATURES
        .lock()
        .unwrap_or_else(PoisonError::into_inner)
        .extend(crate::signatures(source));
}

/// Returns the return type of a typed function that a program of this
/// process defines: its text, or empty text if the signature has none.
/// Returns `None` for a function without a typed signature.
pub fn return_type(name: &str) -> Option<String> {
    let types = RETURN_TYPES.lock().unwrap_or_else(PoisonError::into_inner);
    types.get(name).cloned()
}

/// Returns the parameters of a typed function that a program of this
/// process defines, or `None` for a function without a typed signature.
pub fn signature(name: &str) -> Option<Vec<ParameterRecord>> {
    let signatures = SIGNATURES.lock().unwrap_or_else(PoisonError::into_inner);
    signatures.get(name).cloned()
}
