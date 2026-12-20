//! The translator of a lucash program: it turns each line into bash, keeps
//! the names that `var` and `const` declared, and closes each block.

use std::collections::BTreeSet;

use crate::{
    blocks, condition, contract_bash, declaration, each, for_of, module, needs, quoted_lines,
    signature, translated::Translated, type_alias,
};

#[derive(Default, Clone)]
pub struct Translator {
    /// The names that `var` and `const` declared.
    pub declared: BTreeSet<String>,
    /// The blocks whose `}` a later line closes.
    pub blocks: Vec<blocks::Block>,
}

impl Translator {
    /// Returns the bash text of a program. A line inside a quoted string or
    /// a heredoc stays text. The search for these lines tokenizes the whole
    /// text, which costs memory for a large file, so it runs only when some
    /// line of the text translates.
    pub fn translate(&mut self, source: &str) -> String {
        let mut trial = self.clone();
        let plain = trial.translate_lines(source, &BTreeSet::new());
        if plain == source {
            *self = trial;
            return plain;
        }
        let quoted = quoted_lines::inside_words(source);
        if quoted.is_empty() {
            *self = trial;
            return plain;
        }
        self.translate_lines(source, &quoted)
    }

    /// Returns the bash text of a program. Each line in `quoted` stays text.
    fn translate_lines(&mut self, source: &str, quoted: &BTreeSet<usize>) -> String {
        let mut roles = contract_bash::roles(source);
        let mut bash = String::with_capacity(source.len());
        for (index, line) in source.split_inclusive('\n').enumerate() {
            if quoted.contains(&index) {
                bash.push_str(line);
                continue;
            }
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
