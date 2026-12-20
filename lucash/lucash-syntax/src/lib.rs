//! Translates lucash syntax into bash that the brush engine runs.
//!
//! Each output line comes from the input line with the same number, so line
//! numbers in errors stay correct.

pub mod contract;
pub mod exports;
pub mod expression;
pub mod operators;
pub mod types;

mod binary;
mod block_call;
mod blocks;
mod contract_bash;
mod declaration;
mod do_blocks;
mod each;
mod for_of;
mod functions;
mod json_operator;
mod module;
mod parameter;
mod parse_error;
mod signature;
mod substitution;
mod template;
mod typed_local;

#[cfg(test)]
mod block_call_tests;
#[cfg(test)]
mod block_tests;
#[cfg(test)]
mod brace_tests;
#[cfg(test)]
mod compare_tests;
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
mod json_operator_tests;
#[cfg(test)]
mod module_tests;
#[cfg(test)]
mod operator_tests;
#[cfg(test)]
mod signature_tests;
#[cfg(test)]
mod template_tests;
#[cfg(test)]
mod tests;
#[cfg(test)]
mod typed_local_tests;
#[cfg(test)]
mod types_tests;

pub use functions::{TypedFunction, return_types, typed_functions};
pub use parameter::BLOCK_TYPE;

use std::{
    collections::BTreeSet,
    sync::{Mutex, PoisonError},
};

/// The start of the name of each function that holds the body of a block
/// on a call, and of its thunk.
pub const BLOCK_PREFIX: &str = "__lucash_block_";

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
    let mut session = SESSION.lock().unwrap_or_else(PoisonError::into_inner);
    let mut translator = Translator {
        session: std::mem::take(&mut *session),
        ..Translator::default()
    };
    let bash = translator.translate(source);
    *session = translator.session;
    bash
}

/// The names that the translator knows, and the number of the last block.
#[derive(Default)]
struct Session {
    declared: BTreeSet<String>,
    bound: BTreeSet<String>,
    blocks: usize,
}

impl Session {
    const fn new() -> Self {
        Self {
            declared: BTreeSet::new(),
            bound: BTreeSet::new(),
            blocks: 0,
        }
    }

    /// Returns `true` if an import bound `name` as a name, or as a name in
    /// a namespace.
    fn binds(&self, name: &str) -> bool {
        self.bound.contains(name)
            || name
                .split_once('.')
                .is_some_and(|(namespace, _name)| self.bound.contains(&format!("{namespace}.")))
    }
}

/// Returns `true` for a `const`, `var`, or typed `local` line, also after
/// `export`. Its expression is a lucash expression, where `${name@J}` has
/// no meaning.
fn is_declaration(text: &str) -> bool {
    let form = module::exported(text).map_or(text, |(_indent, form)| form);
    declaration::parse(form).is_some() || typed_local::parse(form).is_some()
}

/// A translated line, and the byte index in it of the `{` of a block that
/// a later `}` closes, with what happens to that `}`.
struct Translated {
    bash: String,
    block: Option<(usize, blocks::Closing)>,
}

impl From<String> for Translated {
    fn from(bash: String) -> Self {
        Self { bash, block: None }
    }
}

impl Translated {
    /// Returns the opening of a loop that a later `}` closes: `do {`, then
    /// the rest of the line.
    fn block(opening: &str, rest: &str) -> Self {
        let block = Some((opening.len() + 1, blocks::Closing::Done));
        let bash = if rest.is_empty() {
            format!("{opening} {{")
        } else {
            format!("{opening} {{ {rest}")
        };
        Self { bash, block }
    }
}

#[derive(Default)]
struct Translator {
    session: Session,
    blocks: Vec<blocks::Block>,
    block_takers: BTreeSet<String>,
}

impl Translator {
    fn translate(&mut self, source: &str) -> String {
        self.block_takers = functions::block_takers(source);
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
        do_blocks::close(&blocks::close(&bash, &self.blocks))
    }

    /// Translates one line. A line of a function with a contract has its
    /// bash text already, in `role`.
    fn line(&mut self, line: &str, role: Option<Translated>) -> Translated {
        let (text, newline) = line
            .strip_suffix('\n')
            .map_or((line, ""), |text| (text, "\n"));
        let text = if is_declaration(text) {
            std::borrow::Cow::Borrowed(text)
        } else {
            json_operator::rewrite(text)
        };
        let translated = role
            .or_else(|| self.translate_text(&text))
            .unwrap_or_else(|| Translated::from(text.into_owned()));
        Translated {
            bash: format!("{}{newline}", translated.bash),
            block: translated.block,
        }
    }

    fn translate_text(&mut self, text: &str) -> Option<Translated> {
        if let Some(bash) = module::import(text) {
            self.session.bound.extend(module::bound_names(text));
            return Some(bash.into());
        }
        if let Some((indent, form)) = module::exported(text) {
            return self.export(indent, form).map(Translated::from);
        }
        if let Some(signature) = signature::parse(text) {
            return Some(signature.to_bash().into());
        }
        if let Some(for_of) = for_of::parse(text) {
            return Some(Translated::block(&for_of.to_bash(), ""));
        }
        if let Some(each) =
            each::parse(text).filter(|each| self.session.declared.contains(each.values()))
        {
            if each.waits_for_brace() {
                return Some(Translated::block(&each.loop_opening(), each.rest()));
            }
            return Some(each.to_bash().into());
        }
        if let Some(typed) = typed_local::parse(text) {
            return Some(typed.to_bash().into());
        }
        let takes_block = |name: &str| self.session.binds(name) || self.block_takers.contains(name);
        if let Some(call) = block_call::parse(text, takes_block) {
            return Some(self.block_call(&call));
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
        let declaration = declaration::parse(form)?;
        let bash = self.declaration(&declaration);
        Some(format!(
            "{indent}{bash}; __lucash_export {}",
            declaration.name()
        ))
    }

    fn declaration(&mut self, declaration: &declaration::Declaration<'_>) -> String {
        self.session.declared.insert(declaration.name().to_owned());
        declaration.to_bash()
    }

    fn block_call(&mut self, call: &block_call::BlockCall<'_>) -> Translated {
        self.session.blocks += 1;
        let name = format!("{BLOCK_PREFIX}{}", self.session.blocks);
        let opening = call.to_bash(&name);
        Translated {
            bash: opening.bash,
            block: opening.brace.map(|brace| {
                (
                    brace,
                    blocks::Closing::Epilogue(block_call::epilogue(&name)),
                )
            }),
        }
    }
}
