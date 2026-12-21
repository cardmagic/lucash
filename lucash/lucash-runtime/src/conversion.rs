//! The conversion of text from bash to a declared type (section 5.3 of the
//! spec). Typed variables, typed parameters, and the `result` of a
//! contract use it.

use brush_core::ShellValue;
use lucash_syntax::types::{self, Literal, Type};

use crate::{type_check::accepts, value::Value};

pub use crate::mismatch::{describe, noun};

/// Converts text to a value of the type: the value of the first member that
/// takes the text. Returns `None` if no member takes it.
pub fn from_text(expected: &Type, text: &str) -> Option<Value> {
    let json = expected
        .members()
        .iter()
        .any(Type::is_structured)
        .then(|| crate::json::parse(text).ok())
        .flatten();
    let member = types::text_member(expected, text, json.as_ref())?;
    Some(value_of(member, text, json))
}

fn value_of(member: &Type, text: &str, json: Option<Value>) -> Value {
    match member {
        Type::Number | Type::Integer => Value::Number(text.trim().to_owned()),
        Type::Literal(Literal::Number(_)) => Value::Number(text.to_owned()),
        Type::Boolean | Type::Literal(Literal::Boolean(_)) => Value::Boolean(text == "true"),
        Type::Null => Value::Null,
        Type::Array(_) | Type::Record(..) | Type::Object(_) => {
            json.unwrap_or_else(|| Value::Text(text.to_owned()))
        }
        Type::String
        | Type::Any
        | Type::Unknown
        | Type::Block
        | Type::Literal(Literal::Text(_))
        | Type::Union(_)
        | Type::Alias(_) => Value::Text(text.to_owned()),
    }
}

/// Converts a value from the shell to the type. Text converts with
/// [`from_text`]. Each element of a bash array and each value of an
/// associative array converts as text. An empty bash array is `null`. A
/// value of a lucash expression keeps its kind.
pub fn from_shell(expected: &Type, value: &Value) -> Option<Value> {
    if let Value::Text(text) = value {
        return from_text(expected, text);
    }
    expected
        .members()
        .iter()
        .find_map(|member| member_value(member, value))
}

fn member_value(member: &Type, value: &Value) -> Option<Value> {
    let converted = match (member, value) {
        (Type::Union(_), _) => return from_shell(member, value),
        (Type::Null, Value::Array(elements)) if elements.is_empty() => Value::Null,
        (Type::Array(element), Value::Array(elements)) => Value::Array(
            elements
                .iter()
                .map(|item| from_shell(element, item))
                .collect::<Option<_>>()?,
        ),
        (Type::Record(_key, entry), Value::Record(entries)) => Value::Record(
            entries
                .iter()
                .map(|(key, item)| Some((key.clone(), from_shell(entry, item)?)))
                .collect::<Option<_>>()?,
        ),
        (Type::Object(fields), Value::Record(entries)) => Value::Record(
            entries
                .iter()
                .map(|(key, item)| object_entry(fields, key, item))
                .collect::<Option<_>>()?,
        ),
        (_member, other) => other.clone(),
    };
    accepts(member, &converted).then_some(converted)
}

fn object_entry(fields: &[types::Field], key: &str, item: &Value) -> Option<(String, Value)> {
    let value = match fields.iter().find(|field| field.name == key) {
        Some(field) => from_shell(&field.value, item)?,
        None => item.clone(),
    };
    Some((key.to_owned(), value))
}

/// Returns the bash value that holds a converted value, when it differs
/// from the text: an array or a record of JSON text becomes a bash array,
/// `null` becomes empty text, and a number with space around it becomes the
/// number. Returns `None` for each other value, and for a nested array or
/// record, which a bash array cannot hold.
pub fn shell_form(original: &Value, converted: &Value) -> Option<ShellValue> {
    let Value::Text(original_text) = original else {
        return None;
    };
    match converted {
        Value::Null => Some(ShellValue::String(String::new())),
        Value::Array(_) | Value::Record(_) => Some(converted.to_shell_value()),
        Value::Number(number) if number != original_text => {
            Some(ShellValue::String(number.clone()))
        }
        Value::Text(_) | Value::Number(_) | Value::Boolean(_) => None,
    }
}
