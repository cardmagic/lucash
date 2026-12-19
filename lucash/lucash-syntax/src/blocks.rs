//! Closes lucash loops with the bash rules for words: the `}` that matches
//! the `{` of a loop becomes `done`. The tokenizer of the bash engine skips
//! quotes, comments, heredocs, and expansions, so a `}` in an awk program
//! or in a heredoc does not close a loop.

use brush_parser::{Token, TokenizerOptions};

const SEPARATORS: [&str; 12] = [
    "\n", ";", "&", "&&", "||", "|", "|&", ";;", ";&", ";;&", "(", ")",
];

const COMMAND_WORDS: [&str; 9] = ["{", "}", "then", "do", "else", "fi", "done", "esac", "!"];

/// Returns `bash` where each loop `{` at an offset in `blocks` is gone and
/// the `}` that matches it is `done`. A loop without its `}` stays as it
/// is, and so does text that the tokenizer cannot read: the bash parser
/// then reports the error.
pub fn close(bash: &str, blocks: &[usize]) -> String {
    if blocks.is_empty() {
        return bash.to_owned();
    }
    let options = TokenizerOptions {
        enable_extended_globbing: true,
        ..TokenizerOptions::default()
    };
    let Ok(tokens) = brush_parser::tokenize_str_with_options(bash, &options) else {
        return bash.to_owned();
    };
    rewrite(bash, &pairs(&tokens, blocks))
}

/// Returns the offset of each loop `{` with the offset of the `}` that
/// closes it. A `{` opens a group at the start of a command or after
/// `function NAME`, and a `}` closes one only at the start of a command.
fn pairs(tokens: &[Token], blocks: &[usize]) -> Vec<(usize, usize)> {
    let mut open: Vec<Option<usize>> = Vec::new();
    let mut pairs = Vec::new();
    for (index, token) in tokens.iter().enumerate() {
        let Token::Word(word, location) = token else {
            continue;
        };
        let offset = location.start.byte_offset;
        if word == "{" && opens_group(tokens, index) {
            open.push(blocks.contains(&offset).then_some(offset));
        } else if word == "}"
            && starts_command(before(tokens, index, 1))
            && let Some(Some(start)) = open.pop()
        {
            pairs.push((start, offset));
        }
    }
    pairs
}

fn before(tokens: &[Token], index: usize, distance: usize) -> Option<&Token> {
    tokens.get(index.checked_sub(distance)?)
}

fn opens_group(tokens: &[Token], index: usize) -> bool {
    starts_command(before(tokens, index, 1))
        || matches!(before(tokens, index, 2), Some(Token::Word(word, _)) if word == "function")
}

fn starts_command(token: Option<&Token>) -> bool {
    match token {
        None => true,
        Some(Token::Operator(operator, _)) => SEPARATORS.contains(&operator.as_str()),
        Some(Token::Word(word, _)) => COMMAND_WORDS.contains(&word.as_str()),
    }
}

/// Removes the ` {` of each loop and writes `done` for its `}`.
fn rewrite(bash: &str, pairs: &[(usize, usize)]) -> String {
    let mut edits: Vec<(usize, usize, &str)> = pairs
        .iter()
        .flat_map(|&(open, close)| {
            [
                (open.saturating_sub(1), open + 1, ""),
                (close, close + 1, "done"),
            ]
        })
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
