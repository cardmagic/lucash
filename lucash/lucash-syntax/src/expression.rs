//! The lucash expression language.

use std::{fmt, iter::Peekable, str::Chars};

/// A parsed lucash expression.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Expression {
    /// A string literal.
    Text(String),
    /// A number literal, kept as its text.
    Number(String),
    /// An array literal.
    Array(Vec<Self>),
    /// A record literal: keys and values, in source order.
    Record(Vec<(String, Self)>),
}

/// An error in the text of an expression.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ParseError {
    message: String,
}

impl ParseError {
    /// Returns an error with the message.
    pub(crate) const fn new(message: String) -> Self {
        Self { message }
    }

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
            Some('{') => self.record(),
            Some('"') => self.text().map(Expression::Text),
            Some(character) if character == '-' || character.is_ascii_digit() => {
                Ok(Expression::Number(self.number(character)))
            }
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
            if self.list_ends(']')? {
                return Ok(Expression::Array(elements));
            }
        }
    }

    fn record(&mut self) -> Result<Expression, ParseError> {
        let mut entries = Vec::new();
        self.skip_space();
        if self.characters.next_if_eq(&'}').is_some() {
            return Ok(Expression::Record(entries));
        }
        loop {
            let key = self.key()?;
            self.skip_space();
            self.expect(':')?;
            entries.push((key, self.expression()?));
            if self.list_ends('}')? {
                return Ok(Expression::Record(entries));
            }
        }
    }

    fn list_ends(&mut self, close: char) -> Result<bool, ParseError> {
        self.skip_space();
        match self.characters.next() {
            Some(',') => Ok(false),
            Some(character) if character == close => Ok(true),
            Some(character) => Err(ParseError::unexpected(character)),
            None => Err(ParseError::end()),
        }
    }

    fn key(&mut self) -> Result<String, ParseError> {
        self.skip_space();
        if self.characters.next_if_eq(&'"').is_some() {
            return self.text();
        }
        let key = self.word();
        if key.is_empty() {
            return Err(self
                .characters
                .next()
                .map_or_else(ParseError::end, ParseError::unexpected));
        }
        Ok(key)
    }

    fn word(&mut self) -> String {
        let mut word = String::new();
        while let Some(character) = self
            .characters
            .next_if(|character| *character == '_' || character.is_ascii_alphanumeric())
        {
            word.push(character);
        }
        word
    }

    fn number(&mut self, first: char) -> String {
        let mut number = String::from(first);
        while let Some(character) = self
            .characters
            .next_if(|character| *character == '.' || character.is_ascii_digit())
        {
            number.push(character);
        }
        number
    }

    fn expect(&mut self, expected: char) -> Result<(), ParseError> {
        match self.characters.next() {
            Some(character) if character == expected => Ok(()),
            Some(character) => Err(ParseError::unexpected(character)),
            None => Err(ParseError::end()),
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
