//! The methods of arrays that call a function or look at the elements:
//! `map`, `filter`, `reduce`, `find`, `some`, `every`, `includes`, `join`,
//! and `each`.

use lucash_syntax::members::Kind;

use crate::{
    array_order,
    arrows::Arrow,
    evaluate::{EvaluationError, evaluate},
    methods::MethodCall,
    value::{Value, equal},
};

/// Calls a method on an array.
pub fn call(elements: Vec<Value>, call: &MethodCall<'_>) -> Result<Value, EvaluationError> {
    match call.method {
        "map" => map(elements, call),
        "filter" => filter(elements, call),
        "reduce" => reduce(elements, call),
        "find" => find(elements, call),
        "some" => some(&elements, call).map(Value::Boolean),
        "every" => every(&elements, call).map(Value::Boolean),
        "includes" => {
            let wanted = call.value()?;
            Ok(Value::Boolean(
                elements.iter().any(|element| equal(element, &wanted)),
            ))
        }
        "join" => join(&elements, call),
        "slice" => array_order::slice(elements, call),
        "sort" => array_order::sort(elements, call),
        "each" => each(elements, call),
        _ => Err(call.unknown(Kind::Array)),
    }
}

/// Returns the values that a function gets for an element: the element
/// and its index.
fn indexed(element: Value, index: usize) -> Vec<Value> {
    vec![element, Value::Number(index.to_string())]
}

fn map(elements: Vec<Value>, call: &MethodCall<'_>) -> Result<Value, EvaluationError> {
    let arrow = call.arrow()?;
    elements
        .into_iter()
        .enumerate()
        .map(|(index, element)| arrow.call(indexed(element, index), call.names))
        .collect::<Result<_, _>>()
        .map(Value::Array)
}

fn filter(elements: Vec<Value>, call: &MethodCall<'_>) -> Result<Value, EvaluationError> {
    let arrow = call.arrow()?;
    let mut kept = Vec::new();
    for (index, element) in elements.into_iter().enumerate() {
        if arrow.test(indexed(element.clone(), index), call.names)? {
            kept.push(element);
        }
    }
    Ok(Value::Array(kept))
}

/// Gives the function the value so far, each element, and its index. The
/// first value is the second argument, or else the first element.
fn reduce(elements: Vec<Value>, call: &MethodCall<'_>) -> Result<Value, EvaluationError> {
    let (arrow, first) = match call.arguments {
        [function] => (Arrow::of(function, call.method)?, None),
        [function, first] => (
            Arrow::of(function, call.method)?,
            Some(evaluate(first, call.names)?),
        ),
        _ => return Err(call.needs("an arrow function and an optional first value")),
    };
    let mut items = elements.into_iter().enumerate();
    let mut value = match first {
        Some(value) => value,
        None => items
            .next()
            .map(|(_index, element)| element)
            .ok_or_else(|| {
                EvaluationError::new(String::from(
                    "`reduce` of an empty array needs a first value",
                ))
            })?,
    };
    for (index, element) in items {
        let mut values = vec![value];
        values.extend(indexed(element, index));
        value = arrow.call(values, call.names)?;
    }
    Ok(value)
}

fn find(elements: Vec<Value>, call: &MethodCall<'_>) -> Result<Value, EvaluationError> {
    let arrow = call.arrow()?;
    for (index, element) in elements.into_iter().enumerate() {
        if arrow.test(indexed(element.clone(), index), call.names)? {
            return Ok(element);
        }
    }
    Ok(Value::Null)
}

fn some(elements: &[Value], call: &MethodCall<'_>) -> Result<bool, EvaluationError> {
    let arrow = call.arrow()?;
    for (index, element) in elements.iter().enumerate() {
        if arrow.test(indexed(element.clone(), index), call.names)? {
            return Ok(true);
        }
    }
    Ok(false)
}

fn every(elements: &[Value], call: &MethodCall<'_>) -> Result<bool, EvaluationError> {
    let arrow = call.arrow()?;
    for (index, element) in elements.iter().enumerate() {
        if !arrow.test(indexed(element.clone(), index), call.names)? {
            return Ok(false);
        }
    }
    Ok(true)
}

/// Joins the text of each element, as `${…}` gives it, with the separator
/// between them. The separator is `,` if the call gives none.
fn join(elements: &[Value], call: &MethodCall<'_>) -> Result<Value, EvaluationError> {
    let separator = call.optional_text()?.unwrap_or_else(|| String::from(","));
    let texts: Vec<String> = elements.iter().map(Value::element_text).collect();
    Ok(Value::Text(texts.join(&separator)))
}

/// Calls the function for each element, for the effects of its calls, and
/// gives the array.
fn each(elements: Vec<Value>, call: &MethodCall<'_>) -> Result<Value, EvaluationError> {
    let arrow = call.arrow()?;
    for (index, element) in elements.iter().enumerate() {
        arrow.call(indexed(element.clone(), index), call.names)?;
    }
    Ok(Value::Array(elements))
}
