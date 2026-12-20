//! The arithmetic operators of lucash expressions.
//!
//! `+`, `-`, `*`, `/`, and `%` keep whole numbers exact. A number with a
//! fraction uses a 64-bit float. `lsc` and the runtime both use these rules,
//! so an operator has one meaning.

use crate::operators::{Operator, Scalar};

const ZERO: &str = "division by zero";
const TOO_LARGE: &str = "the result is too large for a number";

/// The value of an arithmetic operator.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Arithmetic {
    /// A number, as its shortest decimal text.
    Number(String),
    /// Text: `+` joins two strings.
    Text(String),
}

/// Returns the value of an arithmetic operator on two values. `+` adds two
/// numbers or joins two strings. The other operators need two numbers.
/// Lucash does not change a value of one kind into another kind.
pub fn arithmetic(
    operator: Operator,
    left: Scalar<'_>,
    right: Scalar<'_>,
) -> Result<Arithmetic, String> {
    match (left, right) {
        (Scalar::Number(left_text), Scalar::Number(right_text)) => {
            calculate(operator, left_text, right_text).map(Arithmetic::Number)
        }
        (Scalar::Text(left_text), Scalar::Text(right_text)) if operator == Operator::Add => {
            Ok(Arithmetic::Text(format!("{left_text}{right_text}")))
        }
        (Scalar::Text(_) | Scalar::Number(_) | Scalar::Boolean(_) | Scalar::Null, _) => {
            Err(kinds_error(operator, left, right))
        }
    }
}

/// Returns the number with the other sign.
pub fn negate(number: &str) -> Result<String, String> {
    calculate(Operator::Subtract, "0", number)
}

fn kinds_error(operator: Operator, left: Scalar<'_>, right: Scalar<'_>) -> String {
    let needs = if operator == Operator::Add {
        "adds two numbers or joins two strings"
    } else {
        "needs two numbers"
    };
    format!(
        "`{}` {needs}, but the values are {} and {}",
        operator.symbol(),
        left.kind(),
        right.kind()
    )
}

/// Calculates with two numbers in decimal text. Two whole numbers give a
/// whole number, except for a division that is not exact.
fn calculate(operator: Operator, left: &str, right: &str) -> Result<String, String> {
    match (left.parse::<i128>(), right.parse::<i128>()) {
        (Ok(left_whole), Ok(right_whole)) => whole(operator, left_whole, right_whole)
            .unwrap_or_else(|| fraction(operator, float(left)?, float(right)?)),
        (Ok(_) | Err(_), _) => fraction(operator, float(left)?, float(right)?),
    }
}

/// Calculates with two whole numbers. Returns `None` for a division that
/// is not exact, so that the caller calculates it with fractions.
fn whole(operator: Operator, left: i128, right: i128) -> Option<Result<String, String>> {
    if right == 0 && matches!(operator, Operator::Divide | Operator::Remainder) {
        return Some(Err(String::from(ZERO)));
    }
    let result = match operator {
        Operator::Add => left.checked_add(right),
        Operator::Subtract => left.checked_sub(right),
        Operator::Multiply => left.checked_mul(right),
        Operator::Remainder => left.checked_rem(right),
        Operator::Divide if left.checked_rem(right) == Some(0) => left.checked_div(right),
        Operator::Divide => return None,
        Operator::Coalesce
        | Operator::Or
        | Operator::And
        | Operator::Equal
        | Operator::NotEqual
        | Operator::Less
        | Operator::LessOrEqual
        | Operator::Greater
        | Operator::GreaterOrEqual => return Some(Err(not_arithmetic(operator))),
    };
    Some(
        result
            .map(|number| number.to_string())
            .ok_or_else(|| String::from(TOO_LARGE)),
    )
}

fn fraction(operator: Operator, left: f64, right: f64) -> Result<String, String> {
    let result = match operator {
        Operator::Add => left + right,
        Operator::Subtract => left - right,
        Operator::Multiply => left * right,
        Operator::Divide | Operator::Remainder if right.abs() < f64::MIN_POSITIVE => {
            return Err(String::from(ZERO));
        }
        Operator::Divide => left / right,
        Operator::Remainder => left % right,
        Operator::Coalesce
        | Operator::Or
        | Operator::And
        | Operator::Equal
        | Operator::NotEqual
        | Operator::Less
        | Operator::LessOrEqual
        | Operator::Greater
        | Operator::GreaterOrEqual => return Err(not_arithmetic(operator)),
    };
    if !result.is_finite() {
        return Err(String::from(TOO_LARGE));
    }
    let text = result.to_string();
    Ok(if text == "-0" {
        String::from("0")
    } else {
        text
    })
}

fn float(text: &str) -> Result<f64, String> {
    text.parse()
        .map_err(|_error| format!("\"{text}\" is not a number"))
}

fn not_arithmetic(operator: Operator) -> String {
    format!("`{}` is not an arithmetic operator", operator.symbol())
}
