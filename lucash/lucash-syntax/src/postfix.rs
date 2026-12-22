//! Reads the accesses and calls after a value: `value.key`, `value[index]`,
//! `value?.key`, `value.method(arguments)`, and `name(arguments)`.

use crate::{
    expression::{Expression, Parser},
    parse_error::ParseError,
};

impl Parser<'_> {
    /// Reads a value with each access and call after it.
    pub(crate) fn postfix(&mut self) -> Result<Expression, ParseError> {
        let mut value = self.primary()?;
        if let Expression::Name(name) = &value
            && self.operator_follows("(")
        {
            if let Some(names) = self.names.as_mut() {
                names.pop();
            }
            value = Expression::FunctionCall {
                name: name.clone(),
                arguments: self.arguments()?,
            };
        }
        loop {
            value = if self.operator_follows("?.") {
                self.optional(value)?
            } else if self.operator_follows(".") {
                self.member(value)?
            } else if self.operator_follows("[") {
                self.index(value)?
            } else {
                return Ok(value);
            };
        }
    }

    /// Reads the access or the call after `?.`.
    fn optional(&mut self, object: Expression) -> Result<Expression, ParseError> {
        let optional = Expression::Optional(Box::new(object));
        if self.characters.next_if_eq(&'[').is_some() {
            return self.index(optional);
        }
        self.member(optional)
    }

    /// Reads the name after a `.`, and the arguments if a call follows.
    fn member(&mut self, object: Expression) -> Result<Expression, ParseError> {
        let starts = self
            .characters
            .peek()
            .is_some_and(|character| *character == '_' || character.is_ascii_alphabetic());
        if !starts {
            return Err(self.unexpected());
        }
        if let Some(members) = self.members.as_mut() {
            members.push(self.characters.clone().count());
        }
        let key = self.word();
        if !self.operator_follows("(") {
            return Ok(Expression::Member {
                object: Box::new(object),
                key,
            });
        }
        Ok(Expression::Call {
            receiver: Box::new(object),
            method: key,
            arguments: self.arguments()?,
        })
    }

    /// Reads the expression after a `[`, up to and including its `]`.
    fn index(&mut self, object: Expression) -> Result<Expression, ParseError> {
        let index = self.expression()?;
        self.skip_space();
        self.expect(']')?;
        Ok(Expression::Index {
            object: Box::new(object),
            index: Box::new(index),
        })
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
