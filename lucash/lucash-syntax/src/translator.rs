//! The translator of a lucash program: it turns each line into bash, keeps
//! the names that `var` and `const` declared and the names that `import`
//! bound, and closes each block.

use std::collections::BTreeSet;

use crate::{
    BLOCK_PREFIX, block_call, blocks, condition, contract_bash, declaration, do_blocks, each,
    for_of, functions, module, needs, nested_calls::Nested, quoted_lines, signature,
    translated::Translated, type_alias,
};

/// The names that the translator knows across the parts of a session, and
/// the number of the last block on a call.
#[derive(Default, Clone)]
pub struct Session {
    /// The names that `var` and `const` declared.
    declared: BTreeSet<String>,
    /// The names that `import` bound, and `ns.` for each namespace.
    bound: BTreeSet<String>,
    /// The number of the last block function.
    blocks: usize,
}

impl Session {
    /// Returns a session that knows no names.
    pub const fn new() -> Self {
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

#[derive(Default, Clone)]
pub struct Translator {
    /// The names that the translator knows.
    pub session: Session,
    /// The blocks whose `}` a later line closes.
    pub blocks: Vec<blocks::Block>,
    /// The typed functions of the program whose last parameter is a block.
    block_takers: BTreeSet<String>,
}

impl Translator {
    /// Returns a translator that continues a session.
    pub fn with_session(session: Session) -> Self {
        Self {
            session,
            ..Self::default()
        }
    }

    /// Returns the bash text of a program. A line inside a quoted string or
    /// a heredoc stays text. The search for these lines tokenizes the whole
    /// text, which costs memory for a large file, so it runs only when some
    /// line of the text translates.
    pub fn translate(&mut self, source: &str) -> String {
        self.block_takers = functions::block_takers(source);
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
        do_blocks::close(&blocks::close(&bash, &self.blocks))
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
            self.session.bound.extend(module::bound_names(text));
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
        if let Some(translated) = self.loop_opening(text) {
            return Some(translated);
        }
        if let Some(alias) = type_alias::parse(text) {
            return Some(alias.to_bash().into());
        }
        let takes_block = |name: &str| self.session.binds(name) || self.block_takers.contains(name);
        if let Some(call) = block_call::parse(text, takes_block) {
            return Some(self.block_call(&call));
        }
        let declaration = declaration::parse(text)?;
        Some(self.declaration(&declaration).into())
    }

    /// Translates the first line of a `for (… of …)` loop or of an `.each`
    /// block on a declared name.
    fn loop_opening(&self, text: &str) -> Option<Translated> {
        if let Some(for_of) = for_of::parse(text) {
            return Some(Translated::block(
                &for_of.to_bash(),
                "",
                blocks::Closing::Done,
            ));
        }
        let each =
            each::parse(text).filter(|each| self.session.declared.contains(each.values()))?;
        if each.waits_for_brace() {
            return Some(Translated::block(
                &each.loop_opening(),
                each.rest(),
                blocks::Closing::Done,
            ));
        }
        Some(each.to_bash().into())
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
        self.session.declared.insert(declaration.name().to_owned());
        declaration.to_bash()
    }

    /// Returns the opening line of a block on a call. The block function
    /// gets the next number of the session, and each block call after the
    /// opener on the line gets the numbers after it.
    fn block_call(&mut self, call: &block_call::BlockCall<'_>) -> Translated {
        let mut blocks = self.session.blocks + 1;
        let name = format!("{BLOCK_PREFIX}{blocks}");
        let takes_block = |candidate: &str| {
            self.session.binds(candidate) || self.block_takers.contains(candidate)
        };
        let rest = Nested {
            takes_block: &takes_block,
            blocks: &mut blocks,
        }
        .translate(call.rest());
        self.session.blocks = blocks;
        let opening = call.to_bash(&name, &rest);
        Translated {
            bash: opening.bash,
            block: opening.brace.map(|brace| {
                let epilogue = block_call::epilogue(&name);
                (brace, blocks::Closing::Epilogue(epilogue))
            }),
        }
    }
}
