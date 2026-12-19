//! The operators of lucash expressions.

use lucash_syntax::{
    expression::Expression,
    operators::{Operator, Scalar, compare},
};

use crate::{
    evaluate::{EvaluationError, Names, evaluate},
    value::Value,
};

/// Returns the other boolean of the value of the operand.
pub fn not(operand: &Expression, names: &dyn Names) -> Result<Value, EvaluationError> {
    let value = evaluate(operand, names)?;
    boolean(&value, "`!` needs a boolean, but the value is").map(|flag| Value::Boolean(!flag))
}

/// The two operands of a binary operator.
pub struct Operands<'expression> {
    /// The expression before the operator.
    pub left: &'expression Expression,
    /// The expression after the operator.
    pub right: &'expression Expression,
}

/// Returns the value of a binary operator. `&&` and `||` do not evaluate a
/// right side that cannot change the value.
pub fn binary(
    operator: Operator,
    operands: &Operands<'_>,
    names: &dyn Names,
) -> Result<Value, EvaluationError> {
    if !operator.is_comparison() {
        return logic(operator, operands, names);
    }
    let left = evaluate(operands.left, names)?;
    let right = evaluate(operands.right, names)?;
    compare(
        operator,
        scalar(operator, &left)?,
        scalar(operator, &right)?,
    )
    .map(Value::Boolean)
    .map_err(EvaluationError::new)
}

fn logic(
    operator: Operator,
    operands: &Operands<'_>,
    names: &dyn Names,
) -> Result<Value, EvaluationError> {
    let decides = operator == Operator::Or;
    let message = |side: &str| {
        format!(
            "`{}` needs a boolean, but the {side} side is",
            operator.symbol()
        )
    };
    let left = boolean(&evaluate(operands.left, names)?, &message("left"))?;
    if left == decides {
        return Ok(Value::Boolean(decides));
    }
    boolean(&evaluate(operands.right, names)?, &message("right")).map(Value::Boolean)
}

fn scalar(operator: Operator, value: &Value) -> Result<Scalar<'_>, EvaluationError> {
    match value {
        Value::Text(text) => Ok(Scalar::Text(text)),
        Value::Number(number) => Ok(Scalar::Number(number)),
        Value::Boolean(flag) => Ok(Scalar::Boolean(*flag)),
        Value::Null => Ok(Scalar::Null),
        Value::Array(_) | Value::Record(_) => Err(EvaluationError::new(format!(
            "`{}` cannot compare {}",
            operator.symbol(),
            value.kind()
        ))),
    }
}

/// Returns the flag of a boolean value. For another value, the error is the
/// message with the kind of the value after it.
fn boolean(value: &Value, message: &str) -> Result<bool, EvaluationError> {
    match value {
        Value::Boolean(flag) => Ok(*flag),
        Value::Text(_) | Value::Number(_) | Value::Null | Value::Array(_) | Value::Record(_) => {
            Err(EvaluationError::new(format!("{message} {}", value.kind())))
        }
    }
}
