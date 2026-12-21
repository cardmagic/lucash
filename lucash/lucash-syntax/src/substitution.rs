//! Reads the text of a command substitution, `$( … )`, in a string. The
//! bash rules decide where it ends: a `)` in quotes, after `\`, or in a
//! nested pair of parentheses does not end it.

use std::{iter::Peekable, str::Chars};

use crate::parse_error::ParseError;

/// Reads the text after `$(` up to its matching `)`. Returns the text
/// without that `)`.
pub fn command(characters: &mut Peekable<Chars<'_>>) -> Result<String, ParseError> {
    let mut text = String::new();
    let mut depth = 0_usize;
    loop {
        let character = next(characters)?;
        if character == ')' && depth == 0 {
            return Ok(text);
        }
        text.push(character);
        match character {
            '$' if characters.next_if_eq(&'{').is_some() => {
                text.push('{');
                parameter(characters, &mut text)?;
            }
            '(' => depth += 1,
            ')' => depth = depth.saturating_sub(1),
            '\\' => text.push(next(characters)?),
            '\'' => single_quoted(characters, &mut text)?,
            '"' => double_quoted(characters, &mut text)?,
            '`' => backquoted(characters, &mut text)?,
            _ => {}
        }
    }
}

/// Copies the rest of a single-quoted part, with its closing quote.
fn single_quoted(
    characters: &mut Peekable<Chars<'_>>,
    text: &mut String,
) -> Result<(), ParseError> {
    loop {
        let character = next(characters)?;
        text.push(character);
        if character == '\'' {
            return Ok(());
        }
    }
}

/// Copies a parameter expansion as a unit, including nested expansions.
fn parameter(characters: &mut Peekable<Chars<'_>>, text: &mut String) -> Result<(), ParseError> {
    let mut depth = 1_usize;
    while depth > 0 {
        let character = next(characters)?;
        text.push(character);
        match character {
            '}' => depth -= 1,
            '\\' => text.push(next(characters)?),
            '\'' => single_quoted(characters, text)?,
            '"' => double_quoted(characters, text)?,
            '`' => backquoted(characters, text)?,
            '$' if characters.next_if_eq(&'{').is_some() => {
                depth += 1;
                text.push('{');
            }
            '$' if characters.next_if_eq(&'(').is_some() => {
                text.push('(');
                text.push_str(&command(characters)?);
                text.push(')');
            }
            _ => {}
        }
    }
    Ok(())
}

/// Copies a legacy command substitution, preserving escaped backquotes.
fn backquoted(characters: &mut Peekable<Chars<'_>>, text: &mut String) -> Result<(), ParseError> {
    loop {
        let character = next(characters)?;
        text.push(character);
        match character {
            '`' => return Ok(()),
            '\\' => text.push(next(characters)?),
            _ => {}
        }
    }
}

/// Copies the rest of a double-quoted part, with its closing quote. A
/// command substitution in it can hold quotes of its own.
fn double_quoted(
    characters: &mut Peekable<Chars<'_>>,
    text: &mut String,
) -> Result<(), ParseError> {
    loop {
        let character = next(characters)?;
        text.push(character);
        match character {
            '"' => return Ok(()),
            '`' => backquoted(characters, text)?,
            '\\' => text.push(next(characters)?),
            '$' if characters.next_if_eq(&'(').is_some() => {
                text.push('(');
                text.push_str(&command(characters)?);
                text.push(')');
            }
            _ => {}
        }
    }
}

fn next(characters: &mut Peekable<Chars<'_>>) -> Result<char, ParseError> {
    characters.next().ok_or_else(ParseError::end)
}
