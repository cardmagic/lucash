//! A translated line, with the block that it opens.

use crate::blocks::Closing;

/// A translated line, and the byte index in it of the `{` of a block that
/// a later `}` closes, with what happens to that `}`.
pub struct Translated {
    /// The bash text of the line.
    pub bash: String,
    /// The byte index of the `{` of a block, and what happens to its `}`.
    pub block: Option<(usize, Closing)>,
}

impl From<String> for Translated {
    fn from(bash: String) -> Self {
        Self { bash, block: None }
    }
}

impl Translated {
    /// Returns the opening of a block that a later `}` closes: `opening {`,
    /// then the rest of the line.
    pub fn block(opening: &str, rest: &str, closing: Closing) -> Self {
        let block = Some((opening.len() + 1, closing));
        let bash = if rest.is_empty() {
            format!("{opening} {{")
        } else {
            format!("{opening} {{ {rest}")
        };
        Self { bash, block }
    }
}
