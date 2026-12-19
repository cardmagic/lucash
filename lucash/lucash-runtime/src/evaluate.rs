//! Evaluation of lucash expressions.

use std::fmt;

use lucash_syntax::expression::Expression;

use crate::{methods, operators, template, value::Value};

/// Looks up the value of a name.
pub trait Names {
    /// Returns the value of the name, or `None` if nothing declared it.
    fn value_of(&self, name: &str) -> Option<Value>;

    /// Returns the output of a command substitution, without its last
    /// newlines, or `None` if the command did not run.
    fn command_output(&self, _command: &str) -> Option<String> {
        None
    }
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
        Expression::Template(parts) => template::expand(parts, names).map(Value::Text),
        Expression::Number(number) => Ok(Value::Number(number.clone())),
        Expression::Boolean(flag) => Ok(Value::Boolean(*flag)),
        Expression::Null => Ok(Value::Null),
        Expression::Array(elements) => array(elements, names),
        Expression::Record(entries) => record(entries, names),
        Expression::Name(name) => name_value(name, names),
        Expression::Not(operand) => operators::not(operand, names),
        Expression::Negate(operand) => operators::negate(operand, names),
        Expression::Binary {
            operator,
            left,
            right,
        } => operators::binary(*operator, &operators::Operands { left, right }, names),
        Expression::Conditional {
            condition,
            then,
            otherwise,
        } => operators::conditional([condition, then, otherwise], names),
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

fn array(elements: &[Expression], names: &dyn Names) -> Result<Value, EvaluationError> {
    elements
        .iter()
        .map(|element| evaluate(element, names))
        .collect::<Result<_, _>>()
        .map(Value::Array)
}

fn record(entries: &[(String, Expression)], names: &dyn Names) -> Result<Value, EvaluationError> {
    entries
        .iter()
        .map(|(key, value)| Ok((key.clone(), evaluate(value, names)?)))
        .collect::<Result<_, _>>()
        .map(Value::Record)
}

fn name_value(name: &str, names: &dyn Names) -> Result<Value, EvaluationError> {
    names
        .value_of(name)
        .ok_or_else(|| EvaluationError::new(format!("`{name}` is not declared")))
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

    fn command_output(&self, command: &str) -> Option<String> {
        self.outer.command_output(command)
    }
}
