//! The error in the text of an expression or a type.

use std::fmt;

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

    pub(crate) fn unexpected(character: char) -> Self {
        Self {
            message: format!("unexpected `{character}` in expression"),
        }
    }

    pub(crate) fn end() -> Self {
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
