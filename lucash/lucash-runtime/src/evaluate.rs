//! Evaluation of lucash expressions.

use std::fmt;

use lucash_syntax::expression::{Expression, TemplatePart};

use crate::{methods, operators, value::Value};

/// Looks up the value of a name.
pub trait Names {
    /// Returns the value of the name, or `None` if nothing declared it.
    fn value_of(&self, name: &str) -> Option<Value>;
}

/// An error in the evaluation of an expression.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct EvaluationError {
    message: String,
}

impl EvaluationError {
    /// Returns an error with the message.
    pub const fn new(message: String) -> Self {
        Self { message }
    }
}

impl fmt::Display for EvaluationError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str(&self.message)
    }
}

/// Returns the value of an expression.
pub fn evaluate(expression: &Expression, names: &dyn Names) -> Result<Value, EvaluationError> {
    match expression {
        Expression::Text(text) => Ok(Value::Text(text.clone())),
        Expression::Template(parts) => Ok(Value::Text(expand(parts, names))),
        Expression::Number(number) => Ok(Value::Number(number.clone())),
        Expression::Boolean(flag) => Ok(Value::Boolean(*flag)),
        Expression::Not(operand) => operators::not(operand, names),
        Expression::Binary {
            operator,
            left,
            right,
        } => operators::binary(*operator, &operators::Operands { left, right }, names),
        Expression::Array(elements) => elements
            .iter()
            .map(|element| evaluate(element, names))
            .collect::<Result<_, _>>()
            .map(Value::Array),
        Expression::Record(entries) => entries
            .iter()
            .map(|(key, value)| Ok((key.clone(), evaluate(value, names)?)))
            .collect::<Result<_, _>>()
            .map(Value::Record),
        Expression::Name(name) => names
            .value_of(name)
            .ok_or_else(|| EvaluationError::new(format!("`{name}` is not declared"))),
        Expression::Call {
            receiver,
            method,
            arguments,
        } => methods::call(evaluate(receiver, names)?, method, arguments, names),
        Expression::Arrow { .. } => Err(EvaluationError::new(String::from(
            "an arrow function can only be the argument of a method",
        ))),
    }
}

/// Returns the text of a template: each name gives the text of its value, as
/// `$name` does in bash. A name that is not set gives empty text.
fn expand(parts: &[TemplatePart], names: &dyn Names) -> String {
    parts
        .iter()
        .map(|part| match part {
            TemplatePart::Text(text) => text.clone(),
            TemplatePart::Name(name) => names
                .value_of(name)
                .map_or_else(String::new, |value| value.word_text()),
        })
        .collect()
}

/// A name bound to a value, in front of the names of an outer scope.
pub struct Binding<'outer> {
    name: &'outer str,
    value: Value,
    outer: &'outer dyn Names,
}

impl<'outer> Binding<'outer> {
    /// Binds the name to the value in front of the outer names.
    pub const fn new(name: &'outer str, value: Value, outer: &'outer dyn Names) -> Self {
        Self { name, value, outer }
    }
}

impl Names for Binding<'_> {
    fn value_of(&self, name: &str) -> Option<Value> {
        if name == self.name {
            return Some(self.value.clone());
        }
        self.outer.value_of(name)
    }
}
