//! The operators of lucash expressions.

use lucash_syntax::{
    arithmetic::{self, Arithmetic, arithmetic},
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

/// Returns the number of the operand with the other sign.
pub fn negate(operand: &Expression, names: &dyn Names) -> Result<Value, EvaluationError> {
    match evaluate(operand, names)? {
        Value::Number(number) => arithmetic::negate(&number)
            .map(Value::Number)
            .map_err(EvaluationError::new),
        other @ (Value::Text(_)
        | Value::Boolean(_)
        | Value::Null
        | Value::Array(_)
        | Value::Record(_)) => Err(EvaluationError::new(format!(
            "`-` needs a number, but the value is {}",
            other.kind()
        ))),
    }
}

/// Returns the value that the condition chooses: the second expression
/// for `true`, and the third for `false`. Only that value is evaluated.
pub fn conditional(
    [condition, then, otherwise]: [&Expression; 3],
    names: &dyn Names,
) -> Result<Value, EvaluationError> {
    let condition = evaluate(condition, names)?;
    let message = "the condition of `?` needs a boolean, but the value is";
    if boolean(&condition, message)? {
        evaluate(then, names)
    } else {
        evaluate(otherwise, names)
    }
}

/// Returns the kind of the value of the operand, as a string: `string`,
/// `number`, `boolean`, `null`, or `object` for an array or a record.
pub fn type_of(operand: &Expression, names: &dyn Names) -> Result<Value, EvaluationError> {
    let kind = match evaluate(operand, names)? {
        Value::Text(_) => "string",
        Value::Number(_) => "number",
        Value::Boolean(_) => "boolean",
        Value::Null => "null",
        Value::Array(_) | Value::Record(_) => "object",
    };
    Ok(Value::Text(String::from(kind)))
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
    if matches!(operator, Operator::Or | Operator::And) {
        return logic(operator, operands, names);
    }
    if operator == Operator::Coalesce {
        let left = evaluate(operands.left, names)?;
        if left == Value::Null {
            return evaluate(operands.right, names);
        }
        return Ok(left);
    }
    let left = evaluate(operands.left, names)?;
    let right = evaluate(operands.right, names)?;
    let (left, right) = (scalar(operator, &left)?, scalar(operator, &right)?);
    if operator.is_arithmetic() {
        return match arithmetic(operator, left, right) {
            Ok(Arithmetic::Number(number)) => Ok(Value::Number(number)),
            Ok(Arithmetic::Text(text)) => Ok(Value::Text(text)),
            Err(message) => Err(EvaluationError::new(message)),
        };
    }
    compare(operator, left, right)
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
            "`{}` cannot {} {}",
            operator.symbol(),
            if operator.is_arithmetic() {
                "calculate with"
            } else {
                "compare"
            },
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
