//! The declaration-only numeric ABI shared by lsc and the WebAssembly loader.

use std::{collections::BTreeSet, io::Read, path::Path};

use crate::{TypedFunction, signature};

/// The maximum byte length of a WebAssembly declaration file.
pub const MAX_DECLARATION_BYTES: usize = 65536;
const MAX_SIGNATURE_BYTES: usize = 4096;
/// The maximum supported number of parameters per exported function.
pub const MAX_PARAMETERS: usize = 16;
/// The maximum supported number of declared exports.
pub const MAX_FUNCTIONS: usize = 128;

/// A bodyless function declaration with required numeric parameters and a numeric result.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct WasmFunction {
    /// The exported function name.
    pub name: String,
    /// The required parameter names, in order.
    pub parameters: Vec<String>,
}

impl WasmFunction {
    /// Returns the signature under the caller's bound name.
    pub fn typed_function(&self, name: String) -> TypedFunction {
        TypedFunction {
            name,
            parameter_types: vec!["number".to_owned(); self.parameters.len()],
            takes_empty: vec![false; self.parameters.len()],
        }
    }
}

/// Reads a bounded declaration file without evaluating any source.
pub fn read(path: &Path) -> Result<Vec<WasmFunction>, String> {
    let file = std::fs::File::open(path).map_err(|error| error.to_string())?;
    let mut text = String::new();
    let limit = u64::try_from(MAX_DECLARATION_BYTES).map_err(|error| error.to_string())? + 1;
    file.take(limit)
        .read_to_string(&mut text)
        .map_err(|error| error.to_string())?;
    parse(&text)
}

/// Parses the numeric declaration format, rejecting all other forms and duplicate names.
pub fn parse(source: &str) -> Result<Vec<WasmFunction>, String> {
    if source.len() > MAX_DECLARATION_BYTES {
        return Err("WebAssembly declaration file is too large".to_owned());
    }
    let mut functions = Vec::new();
    let mut names = BTreeSet::new();
    for (index, text) in source.lines().enumerate() {
        let line = text.trim();
        if line.is_empty() || line.starts_with('#') {
            continue;
        }
        let number = index + 1;
        let function =
            function(line).map_err(|reason| format!("declaration line {number}: {reason}"))?;
        if !names.insert(function.name.clone()) {
            return Err(format!(
                "declaration line {number}: duplicate export `{}`",
                function.name
            ));
        }
        functions.push(function);
        if functions.len() > MAX_FUNCTIONS {
            return Err("too many WebAssembly declarations".to_owned());
        }
    }
    if functions.is_empty() {
        return Err("WebAssembly declaration file contains no exports".to_owned());
    }
    Ok(functions)
}

fn function(line: &str) -> Result<WasmFunction, String> {
    if !numeric_signature(line) {
        return Err("expected a bounded numeric signature".to_owned());
    }
    let signature = line
        .strip_prefix("export ")
        .and_then(signature::parse_head)
        .ok_or("expected a bodyless export function declaration")?;
    let name = signature.name();
    if signature::identifier(name).is_none() || name.starts_with("__lucash_") {
        return Err("unsupported or reserved WebAssembly function name".to_owned());
    }
    if signature.return_type() != "number" {
        return Err("WebAssembly functions must return number".to_owned());
    }
    let records = signature.parameter_records();
    if records.len() > MAX_PARAMETERS {
        return Err("too many WebAssembly function parameters".to_owned());
    }
    let mut names = BTreeSet::new();
    let mut parameters = Vec::new();
    for record in records {
        if record.kind != "required" || record.type_text != "number" {
            return Err("WebAssembly parameters must be required numbers".to_owned());
        }
        if record.name.starts_with("__lucash_") || !names.insert(record.name.clone()) {
            return Err("duplicate or reserved WebAssembly parameter name".to_owned());
        }
        parameters.push(record.name);
    }
    Ok(WasmFunction {
        name: name.to_owned(),
        parameters,
    })
}

/// Keeps untrusted extensions out of the recursive general type parser.
fn numeric_signature(line: &str) -> bool {
    line.len() <= MAX_SIGNATURE_BYTES
        && line.bytes().all(|byte| {
            byte.is_ascii_alphanumeric()
                || byte.is_ascii_whitespace()
                || matches!(byte, b'_' | b':' | b',' | b'(' | b')')
        })
        && line.matches('(').count() == 1
        && line.matches(')').count() == 1
}

/// Parses an exact signed integer argument of the extension ABI. A trailing
/// carriage return from a CRLF script terminator is ignored.
pub fn integer_argument(text: &str) -> Result<i64, std::num::ParseIntError> {
    text.trim_end_matches('\r').parse()
}
