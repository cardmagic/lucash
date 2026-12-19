//! Closes lucash blocks with the bash rules for words: the `}` that matches
//! the `{` of a loop becomes `done`, the `}` of a branch becomes `fi`, and
//! the `}` that matches the `{` of a function body gets the text that runs
//! after the body. The tokenizer of the bash engine skips quotes, comments,
//! heredocs, and expansions, so a `}` in an awk program or in a heredoc does
//! not close a block.

use brush_parser::Token;

const SEPARATORS: [&str; 12] = [
    "\n", ";", "&", "&&", "||", "|", "|&", ";;", ";&", ";;&", "(", ")",
];

const COMMAND_WORDS: [&str; 9] = ["{", "}", "then", "do", "else", "fi", "done", "esac", "!"];

/// The words after the `}` of a branch that continue its `if`.
const CONTINUATIONS: [&str; 2] = ["else", "elif"];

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
    /// A branch of an `if`: its ` {` goes away. Its `}` goes away before
    /// `else` or `elif`, and becomes `fi` in other places.
    Branch,
    /// The `else` branch of an `if`, the same as [`Closing::Branch`]. It is
    /// a lucash block only if the `}` before its `else` closes a lucash
    /// branch. Else, `} else {` is bash: a group after `then`.
    Else,
}

impl Closing {
    const fn is_branch(&self) -> bool {
        matches!(self, Self::Branch | Self::Else)
    }
}

/// A block and the `}` that closes it.
struct Pair<'blocks> {
    block: &'blocks Block,
    close: usize,
    continued: bool,
}

/// Returns `bash` where each block in `blocks` is closed. A block without
/// its `}` stays as it is, and so does text that the tokenizer cannot read:
/// the bash parser then reports the error.
pub fn close(bash: &str, blocks: &[Block]) -> String {
    if blocks.is_empty() {
        return bash.to_owned();
    }
    let Some(tokens) = crate::tokens::of(bash) else {
        return bash.to_owned();
    };
    rewrite(bash, &pairs(&tokens, blocks))
}

/// Returns each block with the offset of the `}` that closes it. A `{`
/// opens a group at the start of a command or after `function NAME`, and a
/// `}` closes one only at the start of a command.
fn pairs<'blocks>(tokens: &[Token], blocks: &'blocks [Block]) -> Vec<Pair<'blocks>> {
    let mut open: Vec<Option<&Block>> = Vec::new();
    let mut pairs = Vec::new();
    for (index, token) in tokens.iter().enumerate() {
        let Token::Word(word, location) = token else {
            continue;
        };
        let offset = location.start.byte_offset;
        if word == "{" && opens_group(tokens, index) {
            open.push(lucash_block(tokens, index, blocks, &pairs));
        } else if word == "}"
            && starts_command(before(tokens, index, 1))
            && let Some(Some(block)) = open.pop()
        {
            let continued = is_word(tokens.get(index + 1), &CONTINUATIONS);
            pairs.push(Pair {
                block,
                close: offset,
                continued,
            });
        }
    }
    pairs
}

/// Returns the lucash block that the `{` at `index` opens, or `None` for a
/// bash group. The `{` of an `else` opens a lucash block only after the `}`
/// of a lucash branch.
fn lucash_block<'blocks>(
    tokens: &[Token],
    index: usize,
    blocks: &'blocks [Block],
    pairs: &[Pair<'_>],
) -> Option<&'blocks Block> {
    let offset = offset_of(tokens.get(index)?);
    let block = blocks.iter().find(|block| block.offset == offset)?;
    if !matches!(block.closing, Closing::Else) {
        return Some(block);
    }
    let brace = offset_of(before(tokens, index, 2)?);
    pairs
        .last()
        .is_some_and(|pair| pair.close == brace && pair.block.closing.is_branch())
        .then_some(block)
}

fn offset_of(token: &Token) -> usize {
    match token {
        Token::Word(_, location) | Token::Operator(_, location) => location.start.byte_offset,
    }
}

fn before(tokens: &[Token], index: usize, distance: usize) -> Option<&Token> {
    tokens.get(index.checked_sub(distance)?)
}

fn is_word(token: Option<&Token>, words: &[&str]) -> bool {
    matches!(token, Some(Token::Word(word, _)) if words.contains(&word.as_str()))
}

fn opens_group(tokens: &[Token], index: usize) -> bool {
    starts_command(before(tokens, index, 1)) || is_word(before(tokens, index, 2), &["function"])
}

fn starts_command(token: Option<&Token>) -> bool {
    match token {
        None => true,
        Some(Token::Operator(operator, _)) => SEPARATORS.contains(&operator.as_str()),
        Some(Token::Word(word, _)) => COMMAND_WORDS.contains(&word.as_str()),
    }
}

/// Removes the ` {` of each loop and branch, writes `done` or `fi` for its
/// `}`, and writes the epilogue of each function body after its `}`.
fn rewrite(bash: &str, pairs: &[Pair<'_>]) -> String {
    let mut edits: Vec<(usize, usize, &str)> = pairs.iter().flat_map(edits_of).collect();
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

fn edits_of<'pair>(pair: &'pair Pair<'_>) -> Vec<(usize, usize, &'pair str)> {
    let (open, close) = (pair.block.offset, pair.close);
    let opening = (open.saturating_sub(1), open + 1, "");
    match &pair.block.closing {
        Closing::Done => vec![opening, (close, close + 1, "done")],
        Closing::Branch | Closing::Else => {
            let word = if pair.continued { "" } else { "fi" };
            vec![opening, (close, close + 1, word)]
        }
        Closing::Epilogue(text) => vec![(close + 1, close + 1, text.as_str())],
    }
}
