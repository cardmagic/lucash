//! Reads the values that start an expression: literals, names, arrays,
//! records, groups in parentheses, and arrow functions.

use crate::{
    expression::{Expression, Parser},
    parse_error::ParseError,
};

impl Parser<'_> {
    /// Reads one value, without the operators and the calls after it.
    pub(crate) fn primary(&mut self) -> Result<Expression, ParseError> {
        self.skip_space();
        match self.characters.next() {
            Some('[') => self.array(),
            Some('(') => self.group(),
            Some('{') => self.record(),
            Some('"') => crate::template::string(self),
            Some('\'') => crate::template::raw(&mut self.characters),
            Some(character) if character.is_ascii_digit() => {
                Ok(Expression::Number(self.number(character)))
            }
            Some(character) if character == '_' || character.is_ascii_alphabetic() => {
                self.name_or_arrow(character)
            }
            Some(character) => Err(ParseError::unexpected(character)),
            None => Err(ParseError::end()),
        }
    }

    /// Reads the digits of a number after its first character, with at most
    /// one fraction part.
    pub(crate) fn number(&mut self, first: char) -> String {
        let mut number = String::from(first);
        self.digits(&mut number);
        let mut lookahead = self.characters.clone();
        let fraction = lookahead.next_if_eq(&'.').is_some()
            && lookahead.peek().is_some_and(char::is_ascii_digit);
        if fraction {
            self.characters.next();
            number.push('.');
            self.digits(&mut number);
        }
        number
    }

    fn digits(&mut self, number: &mut String) {
        while let Some(character) = self.characters.next_if(char::is_ascii_digit) {
            number.push(character);
        }
    }

    /// Reads the rest of an arrow function after `(`, or a group in
    /// parentheses.
    fn group(&mut self) -> Result<Expression, ParseError> {
        if let Some(parameters) = self.arrow_parameters() {
            return Ok(Expression::Arrow {
                parameters,
                body: Box::new(self.expression()?),
            });
        }
        let inner = self.expression()?;
        self.skip_space();
        self.expect(')')?;
        Ok(inner)
    }

    fn name_or_arrow(&mut self, first: char) -> Result<Expression, ParseError> {
        let place = self.name_place().map(|after| after + 1);
        let name = format!("{first}{}", self.word());
        self.skip_space();
        if !self.arrow_follows() {
            return Ok(match name.as_str() {
                "true" => Expression::Boolean(true),
                "false" => Expression::Boolean(false),
                "null" => Expression::Null,
                _ => {
                    self.record_name(place);
                    Expression::Name(name)
                }
            });
        }
        Ok(Expression::Arrow {
            parameters: vec![name],
            body: Box::new(self.expression()?),
        })
    }

    /// Reads `a, b) =>` after a `(`, if it comes next, and returns the
    /// names. Reads nothing if the parentheses are not the parameters of an
    /// arrow function.
    fn arrow_parameters(&mut self) -> Option<Vec<String>> {
        let mut lookahead = Parser {
            characters: self.characters.clone(),
            members: None,
            names: None,
        };
        let parameters = lookahead.parameter_names()?;
        lookahead.skip_space();
        if !lookahead.arrow_follows() {
            return None;
        }
        self.characters = lookahead.characters;
        Some(parameters)
    }

    fn parameter_names(&mut self) -> Option<Vec<String>> {
        let mut parameters = Vec::new();
        self.skip_space();
        if self.characters.next_if_eq(&')').is_some() {
            return Some(parameters);
        }
        loop {
            self.skip_space();
            let name = self.word();
            if !name.starts_with(|first: char| first == '_' || first.is_ascii_alphabetic()) {
                return None;
            }
            parameters.push(name);
            self.skip_space();
            if self.characters.next_if_eq(&')').is_some() {
                return Some(parameters);
            }
            self.characters.next_if_eq(&',')?;
        }
    }

    fn arrow_follows(&mut self) -> bool {
        let mut lookahead = self.characters.clone();
        let arrow = lookahead.next() == Some('=') && lookahead.next() == Some('>');
        if arrow {
            self.characters = lookahead;
        }
        arrow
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

    /// Reads the `,` after an element, or the character that closes the
    /// list. Returns `true` at the end of the list.
    pub(crate) fn list_ends(&mut self, close: char) -> Result<bool, ParseError> {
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
            return Err(self.unexpected());
        }
        Ok(key)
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
}
