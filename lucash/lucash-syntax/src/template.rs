//! Strings with variables in them: `"$HOME/projects"` and `"${place}s"`.

use std::{iter::Peekable, str::Chars};

use crate::expression::{Expression, ParseError};

/// One part of a string with variables in it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum TemplatePart {
    /// Text that stays as it is.
    Text(String),
    /// The name of a variable whose value goes in its place.
    Name(String),
    /// The text of a command substitution, `$( … )`, whose output goes in
    /// its place.
    Command(String),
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
        match variable(characters)? {
            Some(name) => self.push_name(name),
            None => self.text.push('$'),
        }
        Ok(())
    }

    fn push_name(&mut self, name: String) {
        self.push_part(TemplatePart::Name(name));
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

/// Reads the variable name after a `$`: `name` or `{name}`. Returns `None`
/// if no name follows, so that the `$` stays text.
fn variable(characters: &mut Peekable<Chars<'_>>) -> Result<Option<String>, ParseError> {
    if characters.next_if_eq(&'{').is_none() {
        let starts = characters
            .peek()
            .is_some_and(|character| *character == '_' || character.is_ascii_alphabetic());
        return Ok(starts.then(|| name(characters)));
    }
    let name = name(characters);
    match characters.next() {
        Some('}') if !name.is_empty() => Ok(Some(name)),
        Some(character) => Err(ParseError::unexpected(character)),
        None => Err(ParseError::end()),
    }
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
