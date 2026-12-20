//! Translates lucash syntax into bash that the brush engine runs.
//!
//! Each output line comes from the input line with the same number, so line
//! numbers in errors stay correct.

pub mod arithmetic;
pub mod contract;
pub mod exports;
pub mod expression;
pub mod needs;
pub mod operators;
pub mod session;
pub mod types;

mod assignable;
mod binary;
mod blocks;
mod brackets;
mod condition;
mod condition_chain;
mod contract_bash;
mod declaration;
mod each;
mod for_of;
mod module;
mod parameters;
mod parse_error;
mod postfix;
mod primary;
mod quoted_lines;
mod signature;
mod substitution;
mod template;
mod tokens;
mod translated;
mod translator;
pub mod type_alias;
mod type_aliases;
mod type_display;
mod type_parser;
mod type_values;
mod typed_local;

#[cfg(test)]
mod access_tests;
#[cfg(test)]
mod arithmetic_tests;
#[cfg(test)]
mod arrow_tests;
#[cfg(test)]
mod assignable_tests;
#[cfg(test)]
mod block_tests;
#[cfg(test)]
mod brace_tests;
#[cfg(test)]
mod chain_tests;
#[cfg(test)]
mod compare_tests;
#[cfg(test)]
mod condition_tests;
#[cfg(test)]
mod conditional_tests;
#[cfg(test)]
mod contract_tests;
#[cfg(test)]
mod do_block_tests;
#[cfg(test)]
mod error_tests;
#[cfg(test)]
mod exports_tests;
#[cfg(test)]
mod expression_tests;
#[cfg(test)]
mod module_tests;
#[cfg(test)]
mod needs_tests;
#[cfg(test)]
mod operator_tests;
#[cfg(test)]
mod quoted_lines_tests;
#[cfg(test)]
mod signature_tests;
#[cfg(test)]
mod template_tests;
#[cfg(test)]
mod tests;
#[cfg(test)]
mod type_alias_tests;
#[cfg(test)]
mod type_values_tests;
#[cfg(test)]
mod typed_local_tests;
#[cfg(test)]
mod types_tests;

use std::{
    collections::BTreeSet,
    sync::{Mutex, PoisonError},
};

pub use condition::{ConditionSite, conditions};
use translated::Translated;
use translator::Translator;

/// Returns the bash text for a lucash program.
pub fn translate(source: &str) -> String {
    Translator::default().translate(source)
}

/// Returns the bash text for a lucash program in the session of this
/// process: a name that an earlier call declared stays declared. A shell
/// that reads its input in parts uses this form.
pub fn translate_in_session(source: &str) -> String {
    static DECLARED: Mutex<BTreeSet<String>> = Mutex::new(BTreeSet::new());
    session::record_return_types(source);
    let mut declared = DECLARED.lock().unwrap_or_else(PoisonError::into_inner);
    let mut translator = Translator {
        declared: std::mem::take(&mut *declared),
        ..Translator::default()
    };
    let bash = translator.translate(source);
    *declared = translator.declared;
    bash
}

/// A function with a typed signature.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TypedFunction {
    /// The name of the function.
    pub name: String,
    /// The canonical text of the type of each parameter, in order. The type
    /// of a rest parameter starts with `...`.
    pub parameter_types: Vec<String>,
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

/// Returns the line number of the signature of each function with a
/// contract that lucash translates.
fn contract_heads(source: &str) -> BTreeSet<usize> {
    contract::contracts(source)
        .iter()
        .filter(|contract| contract.translates())
        .map(|contract| contract.line)
        .collect()
}

/// Returns the typed signature on a line: a signature with its `{`, or the
/// signature of a function with a contract.
fn signature_on<'line>(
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
