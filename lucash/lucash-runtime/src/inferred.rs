//! The type that a value has, in the type syntax of section 6. A `const` or
//! `var` without a type keeps it, so that a later read restores numbers,
//! booleans, `null`, and nested values from the text of bash.

use crate::value::Value;

/// Returns the type of a value, or `None` for a value whose type lucash
/// cannot name, such as an empty array.
pub fn infer(value: &Value) -> Option<String> {
    match value {
        Value::Text(_) => Some(String::from("string")),
        Value::Number(_) => Some(String::from("number")),
        Value::Boolean(_) => Some(String::from("boolean")),
        Value::Null => Some(String::from("null")),
        Value::Array(elements) => members(elements.iter()).map(|types| array_of(&types)),
        Value::Record(entries) => record_type(entries),
    }
}

/// Returns the types of the values, each one once, in the order that they
/// first occur. Returns `None` if there are no values, or if a value has no
/// type.
fn members<'value>(values: impl Iterator<Item = &'value Value>) -> Option<Vec<String>> {
    let mut types: Vec<String> = Vec::new();
    for value in values {
        let found = infer(value)?;
        if !types.contains(&found) {
            types.push(found);
        }
    }
    (!types.is_empty()).then_some(types)
}

fn array_of(types: &[String]) -> String {
    match types {
        [single] => format!("{single}[]"),
        _ => format!("({})[]", types.join(" | ")),
    }
}

/// Returns `Record<string, T>` if each value has the type `T`, or else an
/// object type with a type for each key.
fn record_type(entries: &[(String, Value)]) -> Option<String> {
    let types = members(entries.iter().map(|(_key, value)| value))?;
    if let [single] = types.as_slice() {
        return Some(format!("Record<string, {single}>"));
    }
    let fields = entries
        .iter()
        .map(|(key, value)| Some(format!("{}: {}", key_text(key), infer(value)?)))
        .collect::<Option<Vec<_>>>()?;
    Some(format!("{{ {} }}", fields.join("; ")))
}

/// Returns a key as a name, or as a JSON string if it is not a name.
fn key_text(key: &str) -> String {
    let name = key.starts_with(|first: char| first == '_' || first.is_ascii_alphabetic())
        && key
            .chars()
            .all(|character| character == '_' || character.is_ascii_alphanumeric());
    if name {
        return key.to_owned();
    }
    crate::json::text(&Value::Text(key.to_owned()))
}
