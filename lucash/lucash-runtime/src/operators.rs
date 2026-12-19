//! The operators of lucash expressions.

use lucash_syntax::expression::Expression;

use crate::{
    evaluate::{EvaluationError, Names, evaluate},
    value::Value,
};

/// Returns the other boolean of the value of the operand.
pub fn not(operand: &Expression, names: &dyn Names) -> Result<Value, EvaluationError> {
    let value = evaluate(operand, names)?;
    boolean(&value, "`!` needs a boolean, but the value is").map(|flag| Value::Boolean(!flag))
}

/// Returns the flag of a boolean value. For another value, the error is the
/// message with the kind of the value after it.
fn boolean(value: &Value, message: &str) -> Result<bool, EvaluationError> {
    match value {
        Value::Boolean(flag) => Ok(*flag),
        Value::Text(_) | Value::Number(_) | Value::Array(_) | Value::Record(_) => {
            Err(EvaluationError::new(format!("{message} {}", value.kind())))
        }
    }
}
