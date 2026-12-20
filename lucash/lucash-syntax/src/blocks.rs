//! Closes lucash blocks with the bash rules for words: the `}` that matches
//! the `{` of a loop becomes `done`, and the `}` that matches the `{` of a
//! function body gets the text that runs after the body. The tokenizer of
//! the bash engine skips quotes, comments, heredocs, and expansions, so a
//! `}` in an awk program or in a heredoc does not close a block.

use brush_parser::{Token, TokenizerError, TokenizerOptions};

const SEPARATORS: [&str; 12] = [
    "\n", ";", "&", "&&", "||", "|", "|&", ";;", ";&", ";;&", "(", ")",
];

const COMMAND_WORDS: [&str; 9] = ["{", "}", "then", "do", "else", "fi", "done", "esac", "!"];

/// A `{` that a later `}` closes, and what happens to that `}`.
pub struct Block {
    /// The byte offset of the `{` in the bash text.
    pub offset: usize,
    /// What happens to the matching `}`.
    pub closing: Closing,
}

/// What happens to the `}` that closes a block.
#[derive(Clone)]
pub enum Closing {
    /// A loop: its ` {` goes away, and its `}` becomes `done`.
    Done,
    /// A function body: its braces stay, and this text comes after its `}`.
    Epilogue(String),
}

/// Returns `bash` where each block in `blocks` is closed. A block without
/// its `}` stays as it is, and so does text that the tokenizer cannot read:
/// the bash parser then reports the error.
pub fn close(bash: &str, blocks: &[Block]) -> String {
    if blocks.is_empty() {
        return bash.to_owned();
    }
    let Ok(tokens) = tokenize(bash) else {
        return bash.to_owned();
    };
    rewrite(bash, &pairs(&tokens, blocks))
}

/// Returns the tokens of bash text, with the options of the bash engine.
pub fn tokenize(bash: &str) -> Result<Vec<Token>, TokenizerError> {
    let options = TokenizerOptions {
        enable_extended_globbing: true,
        ..TokenizerOptions::default()
    };
    brush_parser::tokenize_str_with_options(bash, &options)
}

/// Returns each block with the offset of the `}` that closes it. A `{`
/// opens a group at the start of a command or after `function NAME`, and a
/// `}` closes one only at the start of a command.
fn pairs<'blocks>(tokens: &[Token], blocks: &'blocks [Block]) -> Vec<(&'blocks Block, usize)> {
    let mut open: Vec<Option<&Block>> = Vec::new();
    let mut pairs = Vec::new();
    for (index, token) in tokens.iter().enumerate() {
        let Token::Word(word, location) = token else {
            continue;
        };
        let offset = location.start.byte_offset;
        if word == "{" && opens_group(tokens, index) {
            open.push(blocks.iter().find(|block| block.offset == offset));
        } else if word == "}"
            && starts_command(before(tokens, index, 1))
            && let Some(Some(block)) = open.pop()
        {
            pairs.push((block, offset));
        }
    }
    pairs
}

/// Returns the token `distance` places before `index`.
pub fn before(tokens: &[Token], index: usize, distance: usize) -> Option<&Token> {
    tokens.get(index.checked_sub(distance)?)
}

fn opens_group(tokens: &[Token], index: usize) -> bool {
    starts_command(before(tokens, index, 1))
        || matches!(before(tokens, index, 2), Some(Token::Word(word, _)) if word == "function")
}

/// Returns `true` if a word after `token` is at the start of a command.
pub fn starts_command(token: Option<&Token>) -> bool {
    match token {
        None => true,
        Some(Token::Operator(operator, _)) => SEPARATORS.contains(&operator.as_str()),
        Some(Token::Word(word, _)) => COMMAND_WORDS.contains(&word.as_str()),
    }
}

/// Removes the ` {` of each loop and writes `done` for its `}`, and writes
/// the epilogue of each function body after its `}`.
fn rewrite(bash: &str, pairs: &[(&Block, usize)]) -> String {
    let mut edits: Vec<(usize, usize, &str)> = pairs
        .iter()
        .flat_map(|&(block, close)| edits_of(block, close))
        .collect();
    edits.sort_unstable();
    let mut result = String::with_capacity(bash.len());
    let mut position = 0;
    for (start, end, text) in edits {
        result.push_str(bash.get(position..start).unwrap_or_default());
        result.push_str(text);
        position = end;
    }
    result.push_str(bash.get(position..).unwrap_or_default());
    result
}

fn edits_of(block: &Block, close: usize) -> Vec<(usize, usize, &str)> {
    let open = block.offset;
    match &block.closing {
        Closing::Done => vec![
            (open.saturating_sub(1), open + 1, ""),
            (close, close + 1, "done"),
        ],
        Closing::Epilogue(text) => vec![(close + 1, close + 1, text.as_str())],
    }
}
