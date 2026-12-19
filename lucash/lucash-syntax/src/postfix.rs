//! Reads the calls after a value: `value.method(arguments)`.

use crate::{
    expression::{Expression, Parser},
    parse_error::ParseError,
};

impl Parser<'_> {
    /// Reads a value with each call after it.
    pub(crate) fn postfix(&mut self) -> Result<Expression, ParseError> {
        let mut receiver = self.primary()?;
        loop {
            self.skip_space();
            if self.characters.next_if_eq(&'.').is_none() {
                return Ok(receiver);
            }
            let method = self.word();
            if method.is_empty() {
                return Err(self.unexpected());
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

    /// Reads the arguments of a call after its `(`, up to and including
    /// its `)`.
    pub(crate) fn arguments(&mut self) -> Result<Vec<Expression>, ParseError> {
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
}
