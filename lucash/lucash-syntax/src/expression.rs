//! The lucash expression language.

use std::{iter::Peekable, str::Chars};

pub use crate::{operators::Operator, parse_error::ParseError, template::TemplatePart};

/// A parsed lucash expression.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Expression {
    /// A string literal.
    Text(String),
    /// A string with variables in it: `"$HOME/projects"`.
    Template(Vec<TemplatePart>),
    /// A number literal, kept as its text.
    Number(String),
    /// `true` or `false`.
    Boolean(bool),
    /// `null`: no value.
    Null,
    /// An array literal.
    Array(Vec<Self>),
    /// A record literal: keys and values, in source order.
    Record(Vec<(String, Self)>),
    /// The name of a declared value or of an arrow function parameter.
    Name(String),
    /// A method call: `receiver.method(arguments)`.
    Call {
        /// The value whose method runs.
        receiver: Box<Self>,
        /// The name of the method.
        method: String,
        /// The arguments, in source order.
        arguments: Vec<Self>,
    },
    /// An arrow function with one parameter: `parameter => body`.
    Arrow {
        /// The name of the parameter.
        parameter: String,
        /// The expression that gives the result.
        body: Box<Self>,
    },
    /// `!operand`: the other boolean.
    Not(Box<Self>),
    /// `left operator right`: a comparison, `&&`, or `||`.
    Binary {
        /// The operator.
        operator: Operator,
        /// The expression before the operator.
        left: Box<Self>,
        /// The expression after the operator.
        right: Box<Self>,
    },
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

/// Reads an expression from its characters.
pub(crate) struct Parser<'text> {
    pub(crate) characters: Peekable<Chars<'text>>,
}

impl Parser<'_> {
    fn expression(&mut self) -> Result<Expression, ParseError> {
        self.or()
    }

    /// Reads `!operand`, or a value with its method calls.
    pub(crate) fn unary(&mut self) -> Result<Expression, ParseError> {
        self.skip_space();
        if self.characters.next_if_eq(&'!').is_some() {
            return Ok(Expression::Not(Box::new(self.unary()?)));
        }
        let primary = self.primary()?;
        self.calls(primary)
    }

    fn primary(&mut self) -> Result<Expression, ParseError> {
        self.skip_space();
        match self.characters.next() {
            Some('[') => self.array(),
            Some('(') => self.group(),
            Some('{') => self.record(),
            Some('"') => crate::template::string(&mut self.characters),
            Some(character) if character == '-' || character.is_ascii_digit() => {
                Ok(Expression::Number(self.number(character)))
            }
            Some(character) if character == '_' || character.is_ascii_alphabetic() => {
                self.name_or_arrow(character)
            }
            Some(character) => Err(ParseError::unexpected(character)),
            None => Err(ParseError::end()),
        }
    }

    fn group(&mut self) -> Result<Expression, ParseError> {
        let inner = self.expression()?;
        self.skip_space();
        self.expect(')')?;
        Ok(inner)
    }

    fn name_or_arrow(&mut self, first: char) -> Result<Expression, ParseError> {
        let name = format!("{first}{}", self.word());
        self.skip_space();
        if !self.arrow_follows() {
            return Ok(match name.as_str() {
                "true" => Expression::Boolean(true),
                "false" => Expression::Boolean(false),
                "null" => Expression::Null,
                _ => Expression::Name(name),
            });
        }
        Ok(Expression::Arrow {
            parameter: name,
            body: Box::new(self.expression()?),
        })
    }

    fn arrow_follows(&mut self) -> bool {
        let mut lookahead = self.characters.clone();
        let arrow = lookahead.next() == Some('=') && lookahead.next() == Some('>');
        if arrow {
            self.characters = lookahead;
        }
        arrow
    }

    fn calls(&mut self, mut receiver: Expression) -> Result<Expression, ParseError> {
        loop {
            self.skip_space();
            if self.characters.next_if_eq(&'.').is_none() {
                return Ok(receiver);
            }
            let method = self.word();
            if method.is_empty() {
                return Err(self
                    .characters
                    .next()
                    .map_or_else(ParseError::end, ParseError::unexpected));
            }
            self.skip_space();
            self.expect('(')?;
            let arguments = self.arguments()?;
            receiver = Expression::Call {
                receiver: Box::new(receiver),
                method,
                arguments,
            };
        }
    }

    fn arguments(&mut self) -> Result<Vec<Expression>, ParseError> {
        let mut arguments = Vec::new();
        self.skip_space();
        if self.characters.next_if_eq(&')').is_some() {
            return Ok(arguments);
        }
        loop {
            arguments.push(self.expression()?);
            if self.list_ends(')')? {
                return Ok(arguments);
            }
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

    /// Skips the space before the next character.
    pub(crate) fn skip_space(&mut self) {
        while self
            .characters
            .next_if(|character| character.is_whitespace())
            .is_some()
        {}
    }
}
