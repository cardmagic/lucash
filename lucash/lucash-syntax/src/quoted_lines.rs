//! The lines that start inside a word of bash text: in a quoted string over
//! several lines, or in the body of a heredoc. Such a line is text, not a
//! command, so it gets no lucash translation. An awk or perl program in
//! single quotes often has lines such as `if (x > 1) {`.

use std::collections::BTreeSet;

use brush_parser::Token;

use crate::tokens;

/// Returns the index of each line, from 0, whose first byte is inside a
/// token of the text. If the tokenizer cannot read the text, the set is
/// empty, so each line gets its usual translation. The time is linear in
/// the size of the text, so a large completion file stays fast.
pub fn inside_words(source: &str) -> BTreeSet<usize> {
    let Some(tokens) = tokens::of(source) else {
        return BTreeSet::new();
    };
    tokens
        .iter()
        .enumerate()
        .flat_map(|(index, token)| covered_lines(&tokens, index, token))
        .collect()
}

/// Returns the index of each line whose start is inside the token. A line
/// starts inside a token that started on an earlier line and ends after the
/// start of the line. The body of a heredoc starts at the start of its
/// first line, and that line counts too.
fn covered_lines(tokens: &[Token], index: usize, token: &Token) -> std::ops::Range<usize> {
    let (Token::Word(_, span) | Token::Operator(_, span)) = token;
    let body = matches!(
        tokens::before(tokens, index, 2),
        Some(Token::Operator(operator, _)) if operator == "<<" || operator == "<<-"
    );
    let first_line = if body {
        span.start.line
    } else {
        span.start.line + 1
    };
    let after_last_line = if span.end.column > 1 {
        span.end.line + 1
    } else {
        span.end.line
    };
    let first = first_line.saturating_sub(1);
    first..after_last_line.saturating_sub(1).max(first)
}
