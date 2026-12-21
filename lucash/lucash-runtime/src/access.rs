//! Accesses and method calls: `value.key`, `value[index]`, `value?.key`,
//! and `value.method(arguments)`. After a `?.` that finds `null`, the rest
//! of the chain gives `null`, as in TypeScript.

use lucash_syntax::{
    expression::Expression,
    members::{self, LENGTH},
};

use crate::{
    calls,
    evaluate::{EvaluationError, Names, evaluate},
    methods,
    value::Value,
};

/// Returns the value of an access or a call, with the chain before it.
pub fn chain(expression: &Expression, names: &dyn Names) -> Result<Value, EvaluationError> {
    Ok(link(expression, names)?.unwrap_or(Value::Null))
}

/// Returns the value of one link of a chain, or `None` after a `?.` that
/// found `null`.
fn link(expression: &Expression, names: &dyn Names) -> Result<Option<Value>, EvaluationError> {
    match expression {
        Expression::Optional(inner) => {
            Ok(link(inner, names)?.filter(|value| *value != Value::Null))
        }
        Expression::Member { object, key } => member(object, key, names),
        Expression::Index { object, index } => link(object, names)?
            .map(|value| element(value, &evaluate(index, names)?))
            .transpose(),
        Expression::Call {
            receiver,
            method,
            arguments,
        } => method_call(receiver, method, arguments, names),
        Expression::Text(_)
        | Expression::Template(_)
        | Expression::Number(_)
        | Expression::Boolean(_)
        | Expression::Null
        | Expression::Array(_)
        | Expression::Record(_)
        | Expression::Name(_)
        | Expression::FunctionCall { .. }
        | Expression::Arrow { .. }
        | Expression::Not(_)
        | Expression::Negate(_)
        | Expression::TypeOf(_)
        | Expression::Binary { .. }
        | Expression::Conditional { .. } => evaluate(expression, names).map(Some),
    }
}

/// Returns `object.key`. On a name that nothing declared, such as the name
/// of an `import * as` namespace, `name.value` reads the value that the
/// import binds.
fn member(
    object: &Expression,
    key: &str,
    names: &dyn Names,
) -> Result<Option<Value>, EvaluationError> {
    if let Some(namespace) = undeclared(object, names) {
        let qualified = format!("{namespace}.{key}");
        return names
            .value_of(&qualified)
            .map(Some)
            .ok_or_else(|| EvaluationError::new(format!("`{qualified}` is not declared")));
    }
    link(object, names)?
        .map(|value| property(value, key))
        .transpose()
}

/// Calls a method of a value. On a name that nothing declared, such as
/// the name of an `import * as` namespace, `name.function(arguments)` calls
/// the function `name.function`.
fn method_call(
    receiver: &Expression,
    method: &str,
    arguments: &[Expression],
    names: &dyn Names,
) -> Result<Option<Value>, EvaluationError> {
    if let Some(namespace) = undeclared(receiver, names) {
        return calls::call(&format!("{namespace}.{method}"), arguments, names).map(Some);
    }
    link(receiver, names)?
        .map(|value| methods::call(value, method, arguments, names))
        .transpose()
}

/// Returns the name of an expression that is a name without a value.
fn undeclared<'expression>(
    expression: &'expression Expression,
    names: &dyn Names,
) -> Option<&'expression str> {
    let Expression::Name(name) = expression else {
        return None;
    };
    names.value_of(name).is_none().then_some(name.as_str())
}

/// Returns `value.key`: a value of a record, or `null` for a key that the
/// record does not have, or the `length` of an array or a string. The table
/// of `lucash_syntax::members` decides which properties a value has.
fn property(value: Value, key: &str) -> Result<Value, EvaluationError> {
    let Some(kind) = value.member_kind() else {
        return Err(EvaluationError::new(format!(
            "null has no property `{key}`: use `?.`"
        )));
    };
    if let Some(message) = members::property_error(kind, key) {
        return Err(EvaluationError::new(message));
    }
    match (value, key) {
        (Value::Record(entries), _) => Ok(entries
            .into_iter()
            .find(|(entry_key, _entry)| entry_key == key)
            .map_or(Value::Null, |(_key, entry)| entry)),
        (Value::Array(elements), LENGTH) => Ok(count(elements.len())),
        (Value::Text(text), LENGTH) => Ok(count(text.chars().count())),
        (
            other @ (Value::Null
            | Value::Text(_)
            | Value::Number(_)
            | Value::Boolean(_)
            | Value::Array(_)),
            _,
        ) => Err(EvaluationError::new(members::unknown_property(
            other.kind(),
            key,
        ))),
    }
}

/// Returns `value[index]`: an element of an array, a value of a record, or
/// a character of a string. An index outside the value gives `null`.
fn element(value: Value, index: &Value) -> Result<Value, EvaluationError> {
    match (value, index) {
        (Value::Array(elements), Value::Number(number)) => {
            Ok(position(number, elements.len(), "an array")?
                .and_then(|at| elements.into_iter().nth(at))
                .unwrap_or(Value::Null))
        }
        (Value::Text(text), Value::Number(number)) => {
            let length = text.chars().count();
            Ok(position(number, length, "a string")?
                .and_then(|at| text.chars().nth(at))
                .map_or(Value::Null, |character| Value::Text(character.to_string())))
        }
        (Value::Record(entries), Value::Text(key)) => property(Value::Record(entries), key),
        (container @ (Value::Array(_) | Value::Text(_)), other) => {
            Err(EvaluationError::new(format!(
                "the index of {} must be a number, but the value is {}",
                container.kind(),
                other.kind()
            )))
        }
        (Value::Record(_), other) => Err(EvaluationError::new(format!(
            "the key of a record must be a string, but the value is {}",
            other.kind()
        ))),
        (Value::Null, _) => Err(EvaluationError::new(String::from(
            "null has no elements: use `?.[`",
        ))),
        (other @ (Value::Number(_) | Value::Boolean(_)), _) => Err(EvaluationError::new(format!(
            "{} has no elements",
            other.kind()
        ))),
    }
}

/// Returns the position of a whole-number index in a value of the length,
/// or `None` for an index outside the value. `kind` names the value.
fn position(number: &str, length: usize, kind: &str) -> Result<Option<usize>, EvaluationError> {
    let whole: i128 = number.parse().map_err(|_error| {
        EvaluationError::new(format!(
            "the index of {kind} must be a whole number, but it is {number}"
        ))
    })?;
    Ok(usize::try_from(whole).ok().filter(|at| *at < length))
}

fn count(length: usize) -> Value {
    Value::Number(length.to_string())
}
