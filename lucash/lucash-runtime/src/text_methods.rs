//! The methods of strings and records.

use lucash_syntax::members::Kind;

use crate::{evaluate::EvaluationError, methods::MethodCall, value::Value};

/// Calls a method on a string.
pub fn string_call(text: &str, call: &MethodCall<'_>) -> Result<Value, EvaluationError> {
    match call.method {
        "startsWith" => Ok(Value::Boolean(text.starts_with(&call.text()?))),
        "endsWith" => Ok(Value::Boolean(text.ends_with(&call.text()?))),
        "includes" => Ok(Value::Boolean(text.contains(&call.text()?))),
        "split" => Ok(Value::Array(split(text, call.optional_text()?.as_deref()))),
        "trim" => changed(call, || text.trim().to_owned()),
        "toUpperCase" => changed(call, || text.to_uppercase()),
        "toLowerCase" => changed(call, || text.to_lowercase()),
        _ => Err(call.unknown(Kind::String)),
    }
}

/// Returns the text that a method without arguments makes.
fn changed(
    call: &MethodCall<'_>,
    change: impl FnOnce() -> String,
) -> Result<Value, EvaluationError> {
    call.no_arguments()?;
    Ok(Value::Text(change()))
}

/// Cuts the text at each separator. Empty text as the separator gives each
/// character, and no separator gives the whole text, as in TypeScript.
fn split(text: &str, separator: Option<&str>) -> Vec<Value> {
    let texts: Vec<String> = match separator {
        None => vec![text.to_owned()],
        Some("") => text.chars().map(String::from).collect(),
        Some(separator) => text.split(separator).map(str::to_owned).collect(),
    };
    texts.into_iter().map(Value::Text).collect()
}

/// Calls a method on a record. The keys keep the order of the record.
pub fn record_call(
    entries: Vec<(String, Value)>,
    call: &MethodCall<'_>,
) -> Result<Value, EvaluationError> {
    let parts: fn((String, Value)) -> Value = match call.method {
        "keys" => |(key, _value)| Value::Text(key),
        "values" => |(_key, value)| value,
        "entries" => |(key, value)| Value::Array(vec![Value::Text(key), value]),
        _ => return Err(call.unknown(Kind::Record)),
    };
    call.no_arguments()?;
    Ok(Value::Array(entries.into_iter().map(parts).collect()))
}
