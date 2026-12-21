//! Strings with variables in them: `"$HOME/projects"`, `"${place}s"`, and
//! `"${count + 1}"`.

use std::{iter::Peekable, str::Chars};

use crate::expression::{Expression, ParseError, Parser};

/// One part of a string with variables in it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum TemplatePart {
    /// Text that stays as it is.
    Text(String),
    /// A variable name or decimal positional parameter whose value goes in its place.
    Name(String),
    /// The text of a command substitution, `$( … )`, whose output goes in
    /// its place.
    Command(String),
    /// An expression in braces, `${ … }`, whose text goes in its place.
    Expression(Box<Expression>),
}

/// Reads a string after its opening `"`, up to and including its closing
/// `"`. A string without a variable is text.
pub fn string(characters: &mut Peekable<Chars<'_>>) -> Result<Expression, ParseError> {
    let mut template = Template::default();
    loop {
        match characters.next() {
            Some('"') => return Ok(template.into_expression()),
            Some('\\') => template
                .text
                .push(characters.next().ok_or_else(ParseError::end)?),
            Some('$') => template.dollar(characters)?,
            Some(character) => template.text.push(character),
            None => return Err(ParseError::end()),
        }
    }
}

#[derive(Default)]
struct Template {
    parts: Vec<TemplatePart>,
    text: String,
}

impl Template {
    fn dollar(&mut self, characters: &mut Peekable<Chars<'_>>) -> Result<(), ParseError> {
        if characters.next_if_eq(&'(').is_some() {
            let command = crate::substitution::command(characters)?;
            self.push_part(TemplatePart::Command(command));
            return Ok(());
        }
        if characters.next_if_eq(&'{').is_some() {
            let part = braced(characters)?;
            self.push_part(part);
            return Ok(());
        }
        match variable(characters) {
            Some(name) => self.push_part(TemplatePart::Name(name)),
            None => self.text.push('$'),
        }
        Ok(())
    }

    fn push_part(&mut self, part: TemplatePart) {
        if !self.text.is_empty() {
            self.parts
                .push(TemplatePart::Text(std::mem::take(&mut self.text)));
        }
        self.parts.push(part);
    }

    fn into_expression(mut self) -> Expression {
        if self.parts.is_empty() {
            return Expression::Text(self.text);
        }
        if !self.text.is_empty() {
            self.parts.push(TemplatePart::Text(self.text));
        }
        Expression::Template(self.parts)
    }
}

/// Reads the expression after `${`, up to and including its `}`. An
/// expression that is only a name gives that name. An exact sequence of
/// digits followed by `}` gives a positional parameter as in bash.
fn braced(characters: &mut Peekable<Chars<'_>>) -> Result<TemplatePart, ParseError> {
    let mut positional = characters.clone();
    let digits: String = std::iter::from_fn(|| positional.next_if(char::is_ascii_digit)).collect();
    if !digits.is_empty() && positional.next_if_eq(&'}').is_some() {
        *characters = positional;
        return Ok(TemplatePart::Name(digits));
    }
    let mut parser = Parser {
        characters: characters.clone(),
    };
    let expression = parser.expression()?;
    parser.skip_space();
    parser.expect('}')?;
    *characters = parser.characters;
    if let Expression::Name(name) = &expression {
        return Ok(TemplatePart::Name(name.clone()));
    }
    Ok(TemplatePart::Expression(Box::new(expression)))
}

/// Reads the variable name after a `$`. Returns `None` if no name follows,
/// so that the `$` stays text.
fn variable(characters: &mut Peekable<Chars<'_>>) -> Option<String> {
    if let Some(digit) = characters.next_if(char::is_ascii_digit) {
        return Some(digit.to_string());
    }
    let starts = characters
        .peek()
        .is_some_and(|character| *character == '_' || character.is_ascii_alphabetic());
    starts.then(|| name(characters))
}

fn name(characters: &mut Peekable<Chars<'_>>) -> String {
    let mut name = String::new();
    while let Some(character) =
        characters.next_if(|character| *character == '_' || character.is_ascii_alphanumeric())
    {
        name.push(character);
    }
    name
}

/// Reads a raw string after its opening `'`, up to and including its
/// closing `'`. It has no variables and no escapes, as in bash.
pub fn raw(characters: &mut Peekable<Chars<'_>>) -> Result<Expression, ParseError> {
    let mut text = String::new();
    loop {
        match characters.next() {
            Some('\'') => return Ok(Expression::Text(text)),
            Some(character) => text.push(character),
            None => return Err(ParseError::end()),
        }
    }
}
