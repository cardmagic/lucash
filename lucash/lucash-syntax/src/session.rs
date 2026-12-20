//! The return types of the typed functions that the programs of this
//! process define. The runtime reads them to convert the output of a call
//! in an expression.

use std::{
    collections::BTreeMap,
    sync::{Mutex, PoisonError},
};

static RETURN_TYPES: Mutex<BTreeMap<String, String>> = Mutex::new(BTreeMap::new());

/// Keeps the return type of each typed function in a program. A later
/// program can define a function again and give it a new type.
pub fn record_return_types(source: &str) {
    let mut types = RETURN_TYPES.lock().unwrap_or_else(PoisonError::into_inner);
    types.extend(crate::return_types(source));
}

/// Returns the return type of a typed function that a program of this
/// process defines: its text, or empty text if the signature has none.
/// Returns `None` for a function without a typed signature.
pub fn return_type(name: &str) -> Option<String> {
    let types = RETURN_TYPES.lock().unwrap_or_else(PoisonError::into_inner);
    types.get(name).cloned()
}
