//! The check of a new value of a typed variable. The type tag of a variable
//! is `name:type`. Brush calls [`check`] at each assignment to a variable
//! with a tag, also from `read`, `mapfile`, and `printf -v`.

use brush_core::ShellValue;
use lucash_syntax::types::{self, Type};

use crate::{contract::convert, type_check::accepts, value::Value};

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

/// Describes the part of a value that does not have the expected type.
fn mismatch(expected: &Type, value: &Value) -> String {
    match (expected, value) {
        (Type::Array(element), Value::Array(elements)) => {
            element_mismatch(element, elements.iter())
        }
        (Type::Record(_key, entry), Value::Record(entries)) => {
            element_mismatch(entry, entries.iter().map(|(_entry_key, item)| item))
        }
        (_, Value::Text(text)) => format!("\"{text}\" is not {}", noun(expected)),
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
            Value::Text(text) => format!("the element \"{text}\" is not {}", noun(expected)),
            Value::Number(_)
            | Value::Boolean(_)
            | Value::Null
            | Value::Array(_)
            | Value::Record(_) => {
                format!("an element is {}", item.kind())
            }
        })
}

/// Names the values of a type, for error messages: `a number`, `null`,
/// `"web1" | "db1"`, or `a number[]`.
pub fn noun(expected: &Type) -> String {
    match expected {
        Type::String => String::from("a string"),
        Type::Number => String::from("a number"),
        Type::Boolean => String::from("a boolean"),
        Type::Null | Type::Literal(_) | Type::Union(_) => expected.to_string(),
        Type::Any
        | Type::Unknown
        | Type::Array(_)
        | Type::Record(..)
        | Type::Object(_)
        | Type::Alias(_) => format!("a {expected}"),
    }
}
