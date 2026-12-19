//! The reason why a value does not convert to a type, for error messages.

use lucash_syntax::types::{Field, Type};

use crate::{
    conversion::{from_shell, from_text},
    value::Value,
};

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

/// Describes the part of a value from the shell that does not convert to
/// the type.
pub fn describe(expected: &Type, value: &Value) -> String {
    if let Value::Text(text) = value {
        return describe_text(expected, text);
    }
    let shaped = expected
        .members()
        .iter()
        .find(|member| same_kind(member, value));
    match (shaped, value) {
        (Some(Type::Array(element)), Value::Array(elements)) => {
            element_mismatch(element, elements.iter())
        }
        (Some(Type::Record(key, entry)), Value::Record(entries)) => {
            record_mismatch(key, entry, entries)
        }
        (Some(Type::Object(fields)), Value::Record(entries)) => field_mismatch(fields, entries),
        (_shaped, other) => format!("the value is {}", other.kind()),
    }
}

const fn same_kind(member: &Type, value: &Value) -> bool {
    matches!(
        (member, value),
        (Type::Array(_), Value::Array(_)) | (Type::Record(..) | Type::Object(_), Value::Record(_))
    )
}

/// Describes text that does not convert. Text for a type of JSON values
/// must be JSON: a JSON value of the wrong shape names its wrong part.
fn describe_text(expected: &Type, text: &str) -> String {
    let only_json = expected.members().iter().all(Type::is_structured);
    if !only_json {
        return format!("\"{text}\" is not {}", noun(expected));
    }
    match crate::json::parse(text) {
        Ok(Value::Text(_json_text)) => String::from("the value is a string"),
        Ok(parsed) => describe(expected, &parsed),
        Err(_error) => format!("\"{text}\" is not JSON text"),
    }
}

fn element_mismatch<'value>(
    expected: &Type,
    mut elements: impl Iterator<Item = &'value Value>,
) -> String {
    elements
        .find(|item| from_shell(expected, item).is_none())
        .map_or_else(String::new, |item| match item {
            Value::Text(text) => format!("the element \"{text}\" is not {}", noun(expected)),
            Value::Number(_)
            | Value::Boolean(_)
            | Value::Null
            | Value::Array(_)
            | Value::Record(_) => format!("an element is {}", item.kind()),
        })
}

fn record_mismatch(key: &Type, entry: &Type, entries: &[(String, Value)]) -> String {
    entries
        .iter()
        .find(|(name, _item)| from_text(key, name).is_none())
        .map_or_else(
            || element_mismatch(entry, entries.iter().map(|(_name, item)| item)),
            |(name, _item)| format!("the key \"{name}\" is not {}", noun(key)),
        )
}

fn field_mismatch(fields: &[Field], entries: &[(String, Value)]) -> String {
    fields
        .iter()
        .find_map(|field| {
            let found = entries.iter().find(|(name, _item)| *name == field.name);
            match found {
                None if field.optional => None,
                None => Some(format!("the field `{}` is missing", field.name)),
                Some((_name, item)) => from_shell(&field.value, item)
                    .is_none()
                    .then(|| format!("the field `{}` is not {}", field.name, noun(&field.value))),
            }
        })
        .unwrap_or_default()
}
