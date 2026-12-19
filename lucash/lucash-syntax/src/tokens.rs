//! The tokens of bash text, from the tokenizer of the bash engine. The
//! tokenizer skips quotes, comments, heredocs, and expansions, so a `;` or
//! a `}` in them is part of a word.

use brush_parser::{Token, TokenizerOptions};

/// The operators after which a command starts.
const SEPARATORS: [&str; 12] = [
    "\n", ";", "&", "&&", "||", "|", "|&", ";;", ";&", ";;&", "(", ")",
];

/// The words after which a command starts.
const COMMAND_WORDS: [&str; 9] = ["{", "}", "then", "do", "else", "fi", "done", "esac", "!"];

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

/// Returns the body of a one-line block with the separator that ends its
/// last command: a `;`, unless the body ends with `;` or `&` already.
pub fn terminated(body: &str) -> String {
    if ends_with_terminator(body) {
        return body.to_owned();
    }
    format!("{body};")
}

/// Returns `true` if the last token of the text is the word `}`. A `}` in
/// quotes is part of a longer word, so it does not count.
pub fn ends_with_brace(text: &str) -> bool {
    of(text)
        .and_then(|tokens| tokens.last().cloned())
        .is_some_and(|token| matches!(token, Token::Word(word, _) if word == "}"))
}

/// Returns the byte offset of the `}` that ends the first branch of a
/// one-line `if`: the first word `}` before the word `else`, else the last
/// token if it is the word `}`.
pub fn branch_end(text: &str) -> Option<usize> {
    let tokens = of(text)?;
    let is_brace = |token: &Token| matches!(token, Token::Word(word, _) if word == "}");
    let before_else = tokens.windows(2).find_map(|pair| match pair {
        [brace, Token::Word(word, _)] if is_brace(brace) && word == "else" => Some(brace),
        _ => None,
    });
    let brace = before_else.or_else(|| tokens.last().filter(|token| is_brace(token)))?;
    match brace {
        Token::Word(_, location) | Token::Operator(_, location) => Some(location.start.byte_offset),
    }
}

/// Returns the byte offset of the first character of a token.
pub fn offset_of(token: &Token) -> usize {
    match token {
        Token::Word(_, location) | Token::Operator(_, location) => location.start.byte_offset,
    }
}

/// Returns the token `distance` places before the token at `index`.
pub fn before(tokens: &[Token], index: usize, distance: usize) -> Option<&Token> {
    tokens.get(index.checked_sub(distance)?)
}

/// Returns `true` if a command starts after the token: at the start of the
/// text, after a separator such as `;` or `&&`, or after a word such as
/// `{`, `then`, or `do`.
pub fn starts_command(token: Option<&Token>) -> bool {
    match token {
        None => true,
        Some(Token::Operator(operator, _)) => SEPARATORS.contains(&operator.as_str()),
        Some(Token::Word(word, _)) => COMMAND_WORDS.contains(&word.as_str()),
    }
}
