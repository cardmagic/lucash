//! Block calls on the line of another block call, such as the inner call in
//! `it "fails" { run -3 { return 3 } }` or in `twice do twice { echo hi };
//! done`. The text after the word that opens the outer block can start a
//! command, so each command there that starts with a name that takes a
//! block becomes a block call too. The inner calls stay on the line, so
//! line numbers stay correct.
//!
//! An inner brace block ends at the first `}` word that no other brace on
//! the line opened: a bash group in command position, or an inner brace
//! block. An inner `do` block gets only its opening here, and the pass that
//! closes `do` blocks finds its `done`.

use brush_parser::Token;

use crate::{BLOCK_PREFIX, GROUP_SUFFIX, block_call, blocks, tokens};

/// What ends the text that a scan reads.
#[derive(Clone, Copy)]
enum End {
    /// The end of the text.
    Text,
    /// The first `}` word that closes no group, after which the scan stops.
    Brace,
}

/// Finds and translates the block calls in the text after the opener of a
/// block call.
pub struct Nested<'session> {
    /// Returns `true` for a name that takes a block.
    pub takes_block: &'session dyn Fn(&str) -> bool,
    /// The number of the last block function of the session.
    pub blocks: &'session mut usize,
}

impl Nested<'_> {
    /// Returns the text with each block call at the start of a command in
    /// it translated. Text that the tokenizer cannot read stays as it is.
    pub fn translate(&mut self, text: &str) -> String {
        self.scan(text, End::Text)
            .map_or_else(|| text.to_owned(), |(bash, _length)| bash)
    }

    /// Returns the bash text of the text up to its end, and the byte length
    /// of the text that the scan read. For `End::Brace`, the bash text does
    /// not have the `}`, and the length counts it. Returns `None` if the
    /// tokenizer cannot read the text, or if no `}` ends it.
    fn scan(&mut self, text: &str, end: End) -> Option<(String, usize)> {
        let tokens = tokens::of(text)?;
        let mut scan = Scan::new(text);
        for (index, token) in tokens.iter().enumerate() {
            let Token::Word(word, location) = token else {
                continue;
            };
            let start = location.start.byte_offset;
            let previous = tokens::before(&tokens, index, 1);
            if start < scan.copied {
                continue;
            }
            if scan.closes(&tokens, index, end) {
                scan.copy_to(start)?;
                return Some((scan.bash, location.end.byte_offset));
            }
            if tokens::starts_command(previous) && (self.takes_block)(word) {
                self.replace(&mut scan, start);
            }
        }
        if matches!(end, End::Brace) {
            return None;
        }
        scan.copy_to(text.len())?;
        Some((scan.bash, text.len()))
    }

    /// Replaces the block call that starts at `start` with its bash text. A
    /// call whose block does not end in the text stays as it is.
    fn replace(&mut self, scan: &mut Scan<'_>, start: usize) {
        let Some((call, length)) = scan.text.get(start..).and_then(|rest| self.call(rest)) else {
            return;
        };
        if scan.copy_to(start).is_some() {
            scan.bash.push_str(&call);
            scan.copied = start + length;
        }
    }

    /// Returns the bash text of a block call at the start of the text, and
    /// the byte length of the text that it replaces: up to its `do`, or up
    /// to the `}` that ends its brace block.
    fn call(&mut self, text: &str) -> Option<(String, usize)> {
        let call = block_call::parse(text, self.takes_block)?;
        let opener_end = text.len() - call.rest().len();
        *self.blocks += 1;
        if call.opens_with_do() {
            let name = format!("{BLOCK_PREFIX}{}{GROUP_SUFFIX}", self.blocks);
            return Some((format!("{{ {}", call.to_bash(&name, "").bash), opener_end));
        }
        let name = format!("{BLOCK_PREFIX}{}", self.blocks);
        let (body, length) = self.scan(call.rest(), End::Brace)?;
        let bash = call.to_bash(&name, &format!("{body} }}")).bash;
        Some((format!("{{ {bash}; }}"), opener_end + length))
    }
}

/// The state of a scan: the bash text so far, the byte offset up to which
/// the text is in it, and the count of open bash groups.
struct Scan<'text> {
    text: &'text str,
    bash: String,
    copied: usize,
    groups: usize,
}

impl<'text> Scan<'text> {
    fn new(text: &'text str) -> Self {
        Self {
            text,
            bash: String::with_capacity(text.len()),
            copied: 0,
            groups: 0,
        }
    }

    /// Copies the text that the bash text does not have yet, up to `offset`.
    fn copy_to(&mut self, offset: usize) -> Option<()> {
        self.bash.push_str(self.text.get(self.copied..offset)?);
        self.copied = offset;
        Some(())
    }

    /// Counts the word at `index`: a `{` that opens a bash group or a
    /// function body, and a `}` that closes one. Returns `true` for a `}`
    /// word that closes no group, if a `}` ends the text.
    fn closes(&mut self, tokens: &[Token], index: usize, end: End) -> bool {
        let Some(Token::Word(word, _location)) = tokens.get(index) else {
            return false;
        };
        if word == "{" && blocks::opens_group(tokens, index) {
            self.groups += 1;
            return false;
        }
        if word != "}" {
            return false;
        }
        if self.groups > 0 {
            self.groups -= 1;
            return false;
        }
        matches!(end, End::Brace)
    }
}
