//! The check of a new value of a typed variable. The type tag of a variable
//! is `name:type`. Brush calls [`check`] at each assignment to a variable
//! with a tag, also from `read`, `mapfile`, and `printf -v`.

use brush_core::ShellValue;
use lucash_syntax::types::{self, Type};

use crate::{contract::convert, json, type_check::accepts, value::Value};

/// Returns the type tag of a variable.
pub fn tag(name: &str, type_text: &str) -> String {
    format!("{name}:{type_text}")
}

/// Checks a value against a type tag. A type that lucash does not know, and
/// a value that is not set, pass.
pub fn check(tag: &str, value: &ShellValue) -> Result<(), String> {
    let Some((name, type_text)) = tag.split_once(':') else {
        return Ok(());
    };
    let (Ok(expected), Some(value)) = (types::parse(type_text), Value::from_shell_value(value))
    else {
        return Ok(());
    };
    let value = convert(type_text, value);
    if accepts(&expected, &value) {
        return Ok(());
    }
    Err(format!(
        "`{name}` must be a {type_text}, but {}",
        mismatch(&expected, &value)
    ))
}

/// Returns the value of expanded text for a declared type, or the reason
/// why the text has none. An array or a record comes from JSON text.
pub fn from_text(text: &str, type_text: &str, expected: &Type) -> Result<Value, String> {
    let value = match expected {
        Type::Array(_) | Type::Record(..) => {
            json::parse(text).map_err(|_error| String::from("the text is not valid JSON"))?
        }
        Type::String | Type::Number | Type::Boolean => Value::Text(text.to_owned()),
    };
    let value = convert(type_text, value);
    if accepts(expected, &value) {
        return Ok(value);
    }
    Err(mismatch(expected, &value))
}

/// Describes the part of a value that does not have the expected type.
fn mismatch(expected: &Type, value: &Value) -> String {
    match (expected, value) {
        (Type::Array(element), Value::Array(elements)) => {
            element_mismatch(element, elements.iter())
        }
        (Type::Record(_key, entry), Value::Record(entries)) => {
            element_mismatch(entry, entries.iter().map(|(_entry_key, item)| item))
        }
        (_, Value::Text(text)) => format!("\"{text}\" is not {}", article(expected)),
        (_, other) => format!("the value is {}", other.kind()),
    }
}

fn element_mismatch<'value>(
    expected: &Type,
    mut elements: impl Iterator<Item = &'value Value>,
) -> String {
    elements
        .find(|item| !accepts(expected, item))
        .map_or_else(String::new, |item| match item {
            Value::Text(text) => format!("the element \"{text}\" is not {}", article(expected)),
            Value::Number(_)
            | Value::Boolean(_)
            | Value::Null
            | Value::Array(_)
            | Value::Record(_) => {
                format!("an element is {}", item.kind())
            }
        })
}

const fn article(expected: &Type) -> &'static str {
    match expected {
        Type::String => "a string",
        Type::Number => "a number",
        Type::Boolean => "a boolean",
        Type::Array(_) => "an array",
        Type::Record(..) => "a record",
    }
}
