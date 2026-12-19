//! The methods of arrays that choose or order the elements: `slice` and
//! `sort`.

use std::cmp::Ordering;

use lucash_syntax::operators::number_order;

use crate::{arrows::Arrow, evaluate::EvaluationError, methods::MethodCall, value::Value};

/// Returns the elements from the start position up to the end position.
/// A negative position counts from the end, as in TypeScript.
pub fn slice(elements: Vec<Value>, call: &MethodCall<'_>) -> Result<Value, EvaluationError> {
    let length = elements.len();
    let mut positions = call
        .values(2)?
        .into_iter()
        .map(|value| position(&value, length, call));
    let start = positions.next().transpose()?.unwrap_or(0);
    let end = positions.next().transpose()?.unwrap_or(length);
    Ok(Value::Array(
        elements.into_iter().take(end).skip(start).collect(),
    ))
}

fn position(value: &Value, length: usize, call: &MethodCall<'_>) -> Result<usize, EvaluationError> {
    let Value::Number(number) = value else {
        return Err(call.needs(&format!(
            "a whole number, but the argument is {}",
            value.kind()
        )));
    };
    let whole: i128 = number
        .parse()
        .map_err(|_error| call.needs(&format!("a whole number, but it is {number}")))?;
    let length = i128::try_from(length).unwrap_or(i128::MAX);
    let from_start = if whole < 0 { length + whole } else { whole };
    Ok(usize::try_from(from_start.clamp(0, length)).unwrap_or(0))
}

/// Returns the elements in order. Without a function, the elements must be
/// all numbers or all strings. A function gets two elements and gives a
/// number: below zero puts the first element first. The sort is stable.
pub fn sort(elements: Vec<Value>, call: &MethodCall<'_>) -> Result<Value, EvaluationError> {
    let sorted = match call.arguments {
        [] => merge_sort(elements, &mut natural_order),
        [_function] => {
            let arrow = call.arrow()?;
            merge_sort(elements, &mut |left, right| {
                function_order(&arrow, left, right, call)
            })
        }
        _ => return Err(call.needs("at most one arrow function")),
    };
    sorted.map(Value::Array)
}

type Order<'order> = dyn FnMut(&Value, &Value) -> Result<Ordering, EvaluationError> + 'order;

fn natural_order(left: &Value, right: &Value) -> Result<Ordering, EvaluationError> {
    match (left, right) {
        (Value::Number(left_number), Value::Number(right_number)) => {
            Ok(number_order(left_number, right_number).unwrap_or(Ordering::Equal))
        }
        (Value::Text(left_text), Value::Text(right_text)) => Ok(left_text.cmp(right_text)),
        _ => Err(EvaluationError::new(format!(
            "`sort` without a function needs numbers or strings of one kind, but the array has {} and {}",
            left.kind(),
            right.kind()
        ))),
    }
}

fn function_order(
    arrow: &Arrow<'_>,
    left: &Value,
    right: &Value,
    call: &MethodCall<'_>,
) -> Result<Ordering, EvaluationError> {
    match arrow.call(vec![left.clone(), right.clone()], call.names)? {
        Value::Number(number) => Ok(number_order(&number, "0").unwrap_or(Ordering::Equal)),
        other @ (Value::Text(_)
        | Value::Boolean(_)
        | Value::Null
        | Value::Array(_)
        | Value::Record(_)) => Err(EvaluationError::new(format!(
            "the function of `sort` must give a number, but it gives {}",
            other.kind()
        ))),
    }
}

/// Sorts with an order that can fail. A merge sort keeps equal elements in
/// their order, and an order that is not consistent cannot stop it.
fn merge_sort(
    mut values: Vec<Value>,
    order: &mut Order<'_>,
) -> Result<Vec<Value>, EvaluationError> {
    if values.len() < 2 {
        return Ok(values);
    }
    let right = values.split_off(values.len() / 2);
    let left = merge_sort(values, order)?;
    let right = merge_sort(right, order)?;
    let mut merged = Vec::with_capacity(left.len() + right.len());
    let mut left = left.into_iter().peekable();
    let mut right = right.into_iter().peekable();
    loop {
        let from_right = match (left.peek(), right.peek()) {
            (Some(first), Some(second)) => order(first, second)? == Ordering::Greater,
            (Some(_), None) => false,
            (None, Some(_)) => true,
            (None, None) => return Ok(merged),
        };
        merged.extend(if from_right {
            right.next()
        } else {
            left.next()
        });
    }
}
