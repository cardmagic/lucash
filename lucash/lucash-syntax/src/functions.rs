//! The typed functions of a lucash program.

use std::collections::BTreeSet;

use crate::{contract, module, signature, types::BLOCK_TYPE};

/// A function with a typed signature.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TypedFunction {
    /// The name of the function.
    pub name: String,
    /// The canonical text of the type of each parameter, in order. The type
    /// of a rest parameter starts with `...`.
    pub parameter_types: Vec<String>,
    /// For each parameter, `true` if it takes empty text in place of its
    /// argument: a parameter with a default value or with `?`.
    pub takes_empty: Vec<bool>,
}

/// Returns each function with a typed signature in a lucash program, also
/// each function after `export`.
pub fn typed_functions(source: &str) -> Vec<TypedFunction> {
    let heads = contract_heads(source);
    source
        .lines()
        .zip(1..)
        .filter_map(|(line, number)| {
            let form = module::exported(line).map_or(line, |(_indent, form)| form);
            signature_on(form, number, &heads)
        })
        .map(|signature| signature.typed_function())
        .collect()
}

/// Returns the name and the parameters of each typed function, in source
/// order.
pub fn signatures(source: &str) -> Vec<(String, Vec<crate::session::ParameterRecord>)> {
    let heads = contract_heads(source);
    source
        .lines()
        .zip(1..)
        .filter_map(|(line, number)| {
            let form = module::exported(line).map_or(line, |(_indent, form)| form);
            signature_on(form, number, &heads)
        })
        .map(|signature| (signature.name().to_owned(), signature.parameter_records()))
        .collect()
}

/// Returns the name and the return type of each typed function, in source
/// order. The return type is empty text for a function without one.
pub fn return_types(source: &str) -> Vec<(String, String)> {
    let heads = contract_heads(source);
    source
        .lines()
        .zip(1..)
        .filter_map(|(line, number)| {
            let form = module::exported(line).map_or(line, |(_indent, form)| form);
            signature_on(form, number, &heads)
        })
        .map(|signature| {
            (
                signature.name().to_owned(),
                signature.return_type().to_owned(),
            )
        })
        .collect()
}

/// Returns the name of each typed function in a program whose last
/// parameter is a block.
pub fn block_takers(source: &str) -> BTreeSet<String> {
    typed_functions(source)
        .into_iter()
        .filter(|function| {
            function
                .parameter_types
                .last()
                .is_some_and(|type_name| type_name == BLOCK_TYPE)
        })
        .map(|function| function.name)
        .collect()
}

/// Returns the line number of the signature of each function with a
/// contract that lucash translates.
pub fn contract_heads(source: &str) -> BTreeSet<usize> {
    contract::contracts(source)
        .iter()
        .filter(|contract| contract.translates())
        .map(|contract| contract.line)
        .collect()
}

/// Returns the typed signature on a line: a signature with its `{`, or the
/// signature of a function with a contract.
pub fn signature_on<'line>(
    form: &'line str,
    line: usize,
    heads: &BTreeSet<usize>,
) -> Option<signature::Signature<'line>> {
    signature::parse(form).or_else(|| {
        heads
            .contains(&line)
            .then(|| signature::parse_head(form))
            .flatten()
    })
}
