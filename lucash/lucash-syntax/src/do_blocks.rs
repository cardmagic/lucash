//! Closes the `do` blocks on calls. The opening line of such a block ends
//! with `function NAME do`: this `do` becomes `{`, and the `done` that
//! matches it becomes `}` and a call of the thunk. The tokenizer of the
//! bash engine skips quotes, comments, and heredocs, so a `done` in them
//! does not close a block. A block without its `done` still gets its `{`,
//! so that a prompt waits for more lines.

use brush_parser::Token;

use crate::{
    BLOCK_PREFIX, GROUP_SUFFIX,
    block_call::epilogue,
    tokens::{self, before, starts_command},
};

const PLACEHOLDER: &str = " do";

/// Returns `bash` where each `do` block on a call is closed.
pub fn close(bash: &str) -> String {
    let marker = format!("function {BLOCK_PREFIX}");
    if !bash.contains(&marker) {
        return bash.to_owned();
    }
    let Some(tokens) = tokens::of(bash) else {
        return open_all(bash);
    };
    apply(bash, edits(&tokens))
}

/// Returns the edits for each placeholder `do` and the `done` that
/// matches it. A `do` of a bash loop pushes no name, so that its `done`
/// stays as it is. A `do` as an argument, as in `echo do`, opens nothing.
fn edits(tokens: &[Token]) -> Vec<(usize, usize, String)> {
    let mut open: Vec<Option<&str>> = Vec::new();
    let mut edits = Vec::new();
    for (index, token) in tokens.iter().enumerate() {
        let Token::Word(word, location) = token else {
            continue;
        };
        let start = location.start.byte_offset;
        let end = location.end.byte_offset;
        if word == "do" && opens_body(tokens, index) {
            let name = placeholder_name(tokens, index);
            if name.is_some() {
                edits.push((start, end, String::from("{")));
            }
            open.push(name);
        } else if word == "done"
            && starts_command(before(tokens, index, 1))
            && let Some(Some(name)) = open.pop()
        {
            let group_end = if name.ends_with(GROUP_SUFFIX) {
                "; }"
            } else {
                ""
            };
            edits.push((start, end, format!("}}{}{group_end}", epilogue(name))));
        }
    }
    edits
}

/// Returns `true` if the `do` at `index` opens a body: a placeholder, a
/// `do` at the start of a command, or the `do` of `for NAME do`.
fn opens_body(tokens: &[Token], index: usize) -> bool {
    let after_loop_name = matches!(
        before(tokens, index, 2),
        Some(Token::Word(word, _)) if word == "for" || word == "select"
    );
    after_loop_name
        || starts_command(before(tokens, index, 1))
        || placeholder_name(tokens, index).is_some()
}

/// Returns the name of the block function if the `do` at `index` comes
/// right after `function NAME`.
fn placeholder_name(tokens: &[Token], index: usize) -> Option<&str> {
    let Some(Token::Word(name, _)) = before(tokens, index, 1) else {
        return None;
    };
    let after_function =
        matches!(before(tokens, index, 2), Some(Token::Word(word, _)) if word == "function");
    let block = name.starts_with(BLOCK_PREFIX) && !name.ends_with("_call");
    (after_function && block).then_some(name.as_str())
}

/// Replaces each placeholder `do` with `{`, for text that the tokenizer
/// cannot read, such as the first lines of a quote at a prompt.
fn open_all(bash: &str) -> String {
    let marker = format!("function {BLOCK_PREFIX}");
    let mut result = String::with_capacity(bash.len());
    let mut rest = bash;
    while let Some(found) = rest.find(&marker) {
        let after = rest.get(found + marker.len()..).unwrap_or_default();
        let digits = after
            .find(|character: char| !character.is_ascii_digit())
            .unwrap_or(after.len());
        let suffix = after
            .get(digits..)
            .filter(|tail| tail.starts_with(GROUP_SUFFIX))
            .map_or(0, |_tail| GROUP_SUFFIX.len());
        let name_length = digits + suffix;
        let head_length = found + marker.len() + name_length;
        result.push_str(rest.get(..head_length).unwrap_or_default());
        rest = rest.get(head_length..).unwrap_or_default();
        if let Some(remainder) = rest.strip_prefix(PLACEHOLDER) {
            result.push_str(" {");
            rest = remainder;
        }
    }
    result.push_str(rest);
    result
}

fn apply(bash: &str, mut edits: Vec<(usize, usize, String)>) -> String {
    edits.sort_unstable();
    let mut result = String::with_capacity(bash.len());
    let mut position = 0;
    for (start, end, text) in edits {
        result.push_str(bash.get(position..start).unwrap_or_default());
        result.push_str(&text);
        position = end;
    }
    result.push_str(bash.get(position..).unwrap_or_default());
    result
}
