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
mod signature;
mod substitution;
mod template;
mod tokens;
mod translated;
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

#[derive(Default)]
struct Translator {
    declared: BTreeSet<String>,
    blocks: Vec<blocks::Block>,
}

impl Translator {
    fn translate(&mut self, source: &str) -> String {
        let mut roles = contract_bash::roles(source);
        let mut bash = String::with_capacity(source.len());
        for (index, line) in source.split_inclusive('\n').enumerate() {
            let translated = self.line(line, roles.remove(&index));
            if let Some((brace_index, closing)) = translated.block {
                self.blocks.push(blocks::Block {
                    offset: bash.len() + brace_index,
                    closing,
                });
            }
            bash.push_str(&translated.bash);
        }
        blocks::close(&bash, &self.blocks)
    }

    /// Translates one line. A line of a function with a contract has its
    /// bash text already, in `role`.
    fn line(&mut self, line: &str, role: Option<Translated>) -> Translated {
        let (text, newline) = line
            .strip_suffix('\n')
            .map_or((line, ""), |text| (text, "\n"));
        let translated = role
            .or_else(|| self.translate_text(text))
            .unwrap_or_else(|| Translated::from(text.to_owned()))
            .with_typed_locals();
        Translated {
            bash: format!("{}{newline}", translated.bash),
            block: translated.block,
        }
    }

    fn translate_text(&mut self, text: &str) -> Option<Translated> {
        if let Some(bash) = needs::line(text) {
            return Some(bash.into());
        }
        if let Some(bash) = module::import(text) {
            return Some(bash.into());
        }
        if let Some((indent, form)) = module::exported(text) {
            return self.export(indent, form).map(Translated::from);
        }
        if let Some(signature) = signature::parse(text) {
            return Some(signature.to_bash().into());
        }
        if let Some(translated) = condition::parse(text).and_then(|line| line.translate()) {
            return Some(translated);
        }
        if let Some(for_of) = for_of::parse(text) {
            return Some(Translated::block(
                &for_of.to_bash(),
                "",
                blocks::Closing::Done,
            ));
        }
        if let Some(each) = each::parse(text).filter(|each| self.declared.contains(each.values())) {
            if each.waits_for_brace() {
                return Some(Translated::block(
                    &each.loop_opening(),
                    each.rest(),
                    blocks::Closing::Done,
                ));
            }
            return Some(each.to_bash().into());
        }
        if let Some(alias) = type_alias::parse(text) {
            return Some(alias.to_bash().into());
        }
        let declaration = declaration::parse(text)?;
        Some(self.declaration(&declaration).into())
    }

    fn export(&mut self, indent: &str, form: &str) -> Option<String> {
        if let Some(signature) = signature::parse(form) {
            return Some(format!(
                "{indent}__lucash_export {}; {}",
                signature.name(),
                signature.to_bash()
            ));
        }
        if let Some(alias) = type_alias::parse(form) {
            return Some(format!(
                "{indent}{}; __lucash_export {}",
                alias.to_bash(),
                alias.name()
            ));
        }
        let declaration = declaration::parse(form)?;
        let bash = self.declaration(&declaration);
        Some(format!(
            "{indent}{bash}; __lucash_export {}",
            declaration.name()
        ))
    }

    fn declaration(&mut self, declaration: &declaration::Declaration<'_>) -> String {
        self.declared.insert(declaration.name().to_owned());
        declaration.to_bash()
    }
}
