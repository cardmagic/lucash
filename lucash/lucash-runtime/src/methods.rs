//! The built-in methods of lucash values.

use lucash_syntax::expression::Expression;

use crate::{
    evaluate::{Binding, EvaluationError, Names, evaluate},
    value::Value,
};

/// Calls a method on a value.
pub fn call(
    receiver: Value,
    method: &str,
    arguments: &[Expression],
    names: &dyn Names,
) -> Result<Value, EvaluationError> {
    match (method, receiver) {
        ("filter", Value::Array(elements)) => filter(elements, arguments, names),
        ("startsWith", Value::Text(text)) => starts_with(&text, arguments, names),
        ("length", _) => Err(EvaluationError::new(String::from(
            "`length` is a property: use `.length` without parentheses",
        ))),
        (_, receiver) => Err(EvaluationError::new(format!(
            "{} has no method `{method}`",
            receiver.kind()
        ))),
    }
}

fn filter(
    elements: Vec<Value>,
    arguments: &[Expression],
    names: &dyn Names,
) -> Result<Value, EvaluationError> {
    let [Expression::Arrow { parameter, body }] = arguments else {
        return Err(EvaluationError::new(String::from(
            "`filter` needs one arrow function",
        )));
    };
    let mut kept = Vec::new();
    for element in elements {
        let binding = Binding::new(parameter, element.clone(), names);
        if evaluate(body, &binding)? == Value::Boolean(true) {
            kept.push(element);
        }
    }
    Ok(Value::Array(kept))
}

fn starts_with(
    text: &str,
    arguments: &[Expression],
    names: &dyn Names,
) -> Result<Value, EvaluationError> {
    let [argument] = arguments else {
        return Err(EvaluationError::new(String::from(
            "`startsWith` needs one argument",
        )));
    };
    let value = evaluate(argument, names)?;
    if let Value::Text(prefix) = &value {
        return Ok(Value::Boolean(text.starts_with(prefix.as_str())));
    }
    Err(EvaluationError::new(format!(
        "`startsWith` needs a string, but the argument is {}",
        value.kind()
    )))
}
