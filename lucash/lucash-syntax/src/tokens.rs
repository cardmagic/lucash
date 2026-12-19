//! The tokens of bash text, from the tokenizer of the bash engine. The
//! tokenizer skips quotes, comments, heredocs, and expansions, so a `;` or
//! a `}` in them is part of a word.

use brush_parser::{Token, TokenizerOptions};

/// Returns the tokens of bash text, or `None` for text that the tokenizer
/// cannot read, such as text with an open quote.
pub fn of(text: &str) -> Option<Vec<Token>> {
    let options = TokenizerOptions {
        enable_extended_globbing: true,
        ..TokenizerOptions::default()
    };
    brush_parser::tokenize_str_with_options(text, &options).ok()
}

/// Returns `true` if the last token of the text is the operator `;` or
/// `&`, which ends a command. A `\;` is a word, so it does not count.
pub fn ends_with_terminator(text: &str) -> bool {
    of(text)
        .and_then(|tokens| tokens.last().cloned())
        .is_some_and(|token| {
            matches!(token, Token::Operator(operator, _) if operator == ";" || operator == "&")
        })
}
