//! The lucash expression language.

use std::{fmt, iter::Peekable, str::Chars};

/// A parsed lucash expression.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Expression {
    /// A string literal.
    Text(String),
    /// An array literal.
    Array(Vec<Self>),
}

/// An error in the text of an expression.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ParseError {
    message: String,
}

impl ParseError {
    fn unexpected(character: char) -> Self {
        Self {
            message: format!("unexpected `{character}` in expression"),
        }
    }

    fn end() -> Self {
        Self {
            message: String::from("the expression ends too early"),
        }
    }
}

impl fmt::Display for ParseError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str(&self.message)
    }
}

/// Parses the text of one expression.
pub fn parse(text: &str) -> Result<Expression, ParseError> {
    let mut parser = Parser {
        characters: text.chars().peekable(),
    };
    let expression = parser.expression()?;
    parser.skip_space();
    parser
        .characters
        .next()
        .map_or(Ok(expression), |character| {
            Err(ParseError::unexpected(character))
        })
}

struct Parser<'text> {
    characters: Peekable<Chars<'text>>,
}

impl Parser<'_> {
    fn expression(&mut self) -> Result<Expression, ParseError> {
        self.skip_space();
        match self.characters.next() {
            Some('[') => self.array(),
            Some('"') => self.text().map(Expression::Text),
            Some(character) => Err(ParseError::unexpected(character)),
            None => Err(ParseError::end()),
        }
    }

    fn array(&mut self) -> Result<Expression, ParseError> {
        let mut elements = Vec::new();
        self.skip_space();
        if self.characters.next_if_eq(&']').is_some() {
            return Ok(Expression::Array(elements));
        }
        loop {
            elements.push(self.expression()?);
            self.skip_space();
            match self.characters.next() {
                Some(',') => {}
                Some(']') => return Ok(Expression::Array(elements)),
                Some(character) => return Err(ParseError::unexpected(character)),
                None => return Err(ParseError::end()),
            }
        }
    }

    fn text(&mut self) -> Result<String, ParseError> {
        let mut text = String::new();
        loop {
            match self.characters.next() {
                Some('"') => return Ok(text),
                Some('\\') => text.push(self.characters.next().ok_or_else(ParseError::end)?),
                Some(character) => text.push(character),
                None => return Err(ParseError::end()),
            }
        }
    }

    fn skip_space(&mut self) {
        while self
            .characters
            .next_if(|character| character.is_whitespace())
            .is_some()
        {}
    }
}
