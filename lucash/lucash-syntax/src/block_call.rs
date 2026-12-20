//! The opening line of a block on a call: `name args do`, `name args {`,
//! and their one-line forms, where `name` is a name that the file bound.
//! The body becomes a function, and a one-line "thunk" function holds the
//! call, so that the call stays on the line of `do`.

use brush_parser::Token;

use crate::tokens;

/// The word that opens a block on a call.
enum Opener {
    /// `do`: the block ends at the bash `done` that matches it.
    Do,
    /// `{`: the block ends at the `}` that matches it.
    Brace,
}

/// A call with a block, split at the word that opens the block.
pub struct BlockCall<'line> {
    indent: &'line str,
    head: &'line str,
    opener: Opener,
    rest: &'line str,
}

/// The bash text of an opening line, and the byte index in it of a `{`
/// whose matching `}` must call the thunk.
pub struct Opening {
    /// The bash text of the line.
    pub bash: String,
    /// The byte index of the `{` of a brace block over several lines.
    pub brace: Option<usize>,
}

/// Parses a line whose command name `is_bound` accepts. The head is a
/// simple command: words only, with no operator before `do` or `{`.
pub fn parse(line: &str, is_bound: impl Fn(&str) -> bool) -> Option<BlockCall<'_>> {
    let text = line.trim_start();
    let indent = line.get(..line.len() - text.len())?;
    let tokens = tokens::of(text)?;
    let Some(Token::Word(name, _)) = tokens.first() else {
        return None;
    };
    if !is_bound(name) {
        return None;
    }
    let (opener, start, end) = find_opener(&tokens)?;
    Some(BlockCall {
        indent,
        head: text.get(..start)?.trim_end(),
        opener,
        rest: text.get(end..)?,
    })
}

/// Returns the opener and its byte range: the first `do` or `{` word after
/// the command name, if only words come before it.
fn find_opener(tokens: &[Token]) -> Option<(Opener, usize, usize)> {
    for token in tokens.iter().skip(1) {
        let Token::Word(word, location) = token else {
            return None;
        };
        let opener = match word.as_str() {
            "do" => Opener::Do,
            "{" => Opener::Brace,
            _ => continue,
        };
        return Some((opener, location.start.byte_offset, location.end.byte_offset));
    }
    None
}

/// Returns the text after the `}` of a block that calls its thunk.
pub fn epilogue(name: &str) -> String {
    format!("; {name}_call \"$@\"")
}

impl<'line> BlockCall<'line> {
    /// Returns the text after the word that opens the block.
    pub const fn rest(&self) -> &'line str {
        self.rest
    }

    /// Returns `true` if the word `do` opens the block.
    pub const fn opens_with_do(&self) -> bool {
        matches!(self.opener, Opener::Do)
    }

    /// Returns the bash text of the line for the block function `name`.
    /// `rest` is the bash text of the text after the word that opens the
    /// block.
    pub fn to_bash(&self, name: &str, rest: &str) -> Opening {
        let opening = format!(
            "{}function {name}_call {{ {} {name}; }}; function {name}",
            self.indent, self.head
        );
        match self.opener {
            Opener::Do => Opening {
                bash: format!("{opening} do{rest}"),
                brace: None,
            },
            Opener::Brace => brace(&opening, name, rest),
        }
    }
}

fn brace(opening: &str, name: &str, rest: &str) -> Opening {
    let Some(body) = one_line_body(rest) else {
        let brace = opening.len() + 1;
        return Opening {
            bash: format!("{opening} {{{rest}"),
            brace: Some(brace),
        };
    };
    Opening {
        bash: format!(
            "{opening} {{ {} }}{}",
            tokens::terminated(&body),
            epilogue(name)
        ),
        brace: None,
    }
}

/// Returns the body of a block that ends on its line with a `}` word, or a
/// null command for an empty body. A `}` in quotes, or a `}` that closes a
/// group of the line, does not end the block.
fn one_line_body(rest: &str) -> Option<String> {
    if !crate::blocks::ends_block(rest) {
        return None;
    }
    let body = rest.trim_end().strip_suffix('}')?.trim();
    Some(if body.is_empty() {
        String::from(":")
    } else {
        body.to_owned()
    })
}
