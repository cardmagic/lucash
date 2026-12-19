//! Evaluation of lucash expressions.

use lucash_syntax::expression::Expression;

use crate::value::Value;

/// Returns the value of an expression.
pub fn evaluate(expression: &Expression) -> Value {
    match expression {
        Expression::Text(text) => Value::Text(text.clone()),
        Expression::Array(elements) => Value::Array(elements.iter().map(evaluate).collect()),
    }
}
