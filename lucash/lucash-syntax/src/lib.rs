//! Translates lucash syntax into bash that the brush engine runs.
//!
//! Each output line comes from the input line with the same number, so line
//! numbers in errors stay correct.

pub mod arithmetic;
pub mod contract;
pub mod docs;
pub mod exports;
pub mod expression;
pub mod members;
pub mod needs;
mod nested_calls;
pub mod operators;
pub mod session;
pub mod types;
pub mod wasm_declaration;
#[cfg(test)]
mod wasm_declaration_tests;

mod assignable;
mod binary;
mod block_call;
mod blocks;
mod brackets;
mod condition;
mod condition_chain;
mod contract_bash;
mod declaration;
mod do_blocks;
mod each;
mod for_of;
mod functions;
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
mod block_call_tests;
#[cfg(test)]
mod block_tests;
#[cfg(test)]
mod block_type_tests;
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
mod docs_tests;
#[cfg(test)]
mod error_tests;
#[cfg(test)]
mod exports_tests;
#[cfg(test)]
mod expression_tests;
#[cfg(test)]
mod json_operator_tests;
#[cfg(test)]
mod members_tests;
#[cfg(test)]
mod module_tests;
#[cfg(test)]
mod needs_tests;
#[cfg(test)]
mod nested_call_tests;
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

use std::sync::{Mutex, PoisonError};

pub use condition::{ConditionSite, conditions};
pub use functions::{TypedFunction, return_types, typed_functions};
pub use signature::ParameterRecord;
use translated::Translated;
use translator::{Session, Translator};
pub use typed_local::{Edit as TypedLocalEdit, edits as typed_local_edits};
pub use types::BLOCK_TYPE;

/// The start of the name of each function that holds the body of a block
/// on a call, and of its thunk.
pub const BLOCK_PREFIX: &str = "__lucash_block_";

/// The start of the name of the variable that gives the value of a typed
/// declaration to `__lucash_type`: `__lucash_value_count=1 __lucash_type local
/// count …`. The name of the declared variable follows it.
pub const VALUE_PREFIX: &str = "__lucash_value_";

/// The end of the name of a block function whose call is in a group: a
/// block call with a `do` block inside a one-line block. The `done` of its
/// block also closes the group.
pub const GROUP_SUFFIX: &str = "_group";

/// Returns the bash text for a lucash program.
pub fn translate(source: &str) -> String {
    Translator::default().translate(source)
}

/// Returns the bash text for a lucash program in the session of this process.
///
/// A name that an earlier call declared or imported stays known, and each
/// block function gets a new name. A shell that reads its input in parts
/// uses this form.
pub fn translate_in_session(source: &str) -> String {
    static SESSION: Mutex<Session> = Mutex::new(Session::new());
    session::record_return_types(source);
    let mut session = SESSION.lock().unwrap_or_else(PoisonError::into_inner);
    let mut translator = Translator::with_session(std::mem::take(&mut *session));
    let bash = translator.translate(source);
    *session = translator.session;
    bash
}
