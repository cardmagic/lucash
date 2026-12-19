//! Translates lucash syntax into bash that the brush engine runs.
//!
//! Each output line comes from the input line with the same number, so line
//! numbers in errors stay correct.

pub mod exports;
pub mod expression;
pub mod types;

mod declaration;
mod each;
mod for_of;
mod module;
mod signature;

#[cfg(test)]
mod block_tests;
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
mod tests;
#[cfg(test)]
mod types_tests;

use std::{
    collections::BTreeSet,
    sync::{Mutex, PoisonError},
};

/// Returns the bash text for a lucash program.
pub fn translate(source: &str) -> String {
    Translator::default().translate(source)
}

/// Returns the bash text for a lucash program in the session of this
/// process: a name that an earlier call declared stays declared. A shell
/// that reads its input in parts uses this form.
pub fn translate_in_session(source: &str) -> String {
    static DECLARED: Mutex<BTreeSet<String>> = Mutex::new(BTreeSet::new());
    let mut declared = DECLARED.lock().unwrap_or_else(PoisonError::into_inner);
    let mut translator = Translator {
        blocks: Vec::new(),
        declared: std::mem::take(&mut *declared),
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
    /// The type of each parameter, in order.
    pub parameter_types: Vec<String>,
}

/// Returns each function with a typed signature in a lucash program, also
/// each function after `export`.
pub fn typed_functions(source: &str) -> Vec<TypedFunction> {
    source
        .lines()
        .map(|line| module::exported(line).map_or(line, |(_indent, form)| form))
        .filter_map(signature::parse)
        .map(|signature| signature.typed_function())
        .collect()
}

/// A block that a later line with only `}` closes.
enum Block {
    /// A bash brace group or function body: its `}` stays.
    Brace,
    /// A lucash loop: its `}` becomes `done`.
    Loop,
}

#[derive(Default)]
struct Translator {
    blocks: Vec<Block>,
    declared: BTreeSet<String>,
}

impl Translator {
    fn translate(&mut self, source: &str) -> String {
        source
            .split_inclusive('\n')
            .map(|line| self.line(line))
            .collect()
    }

    fn line(&mut self, line: &str) -> String {
        let (text, newline) = line
            .strip_suffix('\n')
            .map_or((line, ""), |text| (text, "\n"));
        let bash = self.translate_text(text);
        format!("{}{newline}", bash.as_deref().unwrap_or(text))
    }

    fn translate_text(&mut self, text: &str) -> Option<String> {
        if let Some(bash) = module::import(text) {
            return Some(bash);
        }
        if let Some((indent, form)) = module::exported(text) {
            return self.export(indent, form);
        }
        if let Some(signature) = signature::parse(text) {
            return Some(self.function(&signature));
        }
        if let Some(for_of) = for_of::parse(text) {
            self.blocks.push(Block::Loop);
            return Some(for_of.to_bash());
        }
        if let Some(each) = each::parse(text).filter(|each| self.declared.contains(each.values())) {
            if each.waits_for_brace() {
                self.blocks.push(Block::Loop);
            }
            return Some(each.to_bash());
        }
        if text.trim() == "}" {
            return self.close(text);
        }
        if text.trim_end().ends_with('{') {
            self.blocks.push(Block::Brace);
        }
        let declaration = declaration::parse(text)?;
        Some(self.declaration(&declaration))
    }

    fn export(&mut self, indent: &str, form: &str) -> Option<String> {
        if let Some(signature) = signature::parse(form) {
            let bash = self.function(&signature);
            return Some(format!(
                "{indent}__lucash_export {}; {bash}",
                signature.name()
            ));
        }
        let declaration = declaration::parse(form)?;
        let bash = self.declaration(&declaration);
        Some(format!(
            "{indent}{bash}; __lucash_export {}",
            declaration.name()
        ))
    }

    fn function(&mut self, signature: &signature::Signature<'_>) -> String {
        if !signature.closes() {
            self.blocks.push(Block::Brace);
        }
        signature.to_bash()
    }

    fn declaration(&mut self, declaration: &declaration::Declaration<'_>) -> String {
        self.declared.insert(declaration.name().to_owned());
        declaration.to_bash()
    }

    fn close(&mut self, text: &str) -> Option<String> {
        match self.blocks.pop() {
            Some(Block::Loop) => Some(text.replacen('}', "done", 1)),
            Some(Block::Brace) | None => None,
        }
    }
}
