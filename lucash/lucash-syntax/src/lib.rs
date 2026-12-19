//! Translates lucash syntax into bash that the brush engine runs.
//!
//! Each output line comes from the input line with the same number, so line
//! numbers in errors stay correct.

pub mod expression;
pub mod types;

mod declaration;
mod for_of;
mod signature;

#[cfg(test)]
mod block_tests;
#[cfg(test)]
mod expression_tests;
#[cfg(test)]
mod tests;
#[cfg(test)]
mod types_tests;

/// Returns the bash text for a lucash program.
pub fn translate(source: &str) -> String {
    let mut translator = Translator::default();
    source
        .split_inclusive('\n')
        .map(|line| translator.line(line))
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
}

impl Translator {
    fn line(&mut self, line: &str) -> String {
        let (text, newline) = line
            .strip_suffix('\n')
            .map_or((line, ""), |text| (text, "\n"));
        let bash = self.translate_text(text);
        format!("{}{newline}", bash.as_deref().unwrap_or(text))
    }

    fn translate_text(&mut self, text: &str) -> Option<String> {
        if let Some(signature) = signature::parse(text) {
            self.blocks.push(Block::Brace);
            return Some(signature.to_bash());
        }
        if let Some(for_of) = for_of::parse(text) {
            self.blocks.push(Block::Loop);
            return Some(for_of.to_bash());
        }
        if text.trim() == "}" {
            return self.close(text);
        }
        if text.trim_end().ends_with('{') {
            self.blocks.push(Block::Brace);
        }
        declaration::parse(text).map(|declaration| declaration.to_bash())
    }

    fn close(&mut self, text: &str) -> Option<String> {
        match self.blocks.pop() {
            Some(Block::Loop) => Some(text.replacen('}', "done", 1)),
            Some(Block::Brace) | None => None,
        }
    }
}
