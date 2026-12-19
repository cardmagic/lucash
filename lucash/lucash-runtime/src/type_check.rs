//! Checks of runtime values against lucash types.

use lucash_syntax::types::Type;

use crate::value::Value;

/// Returns `true` if the value has the type.
pub fn accepts(expected: &Type, value: &Value) -> bool {
    match expected {
        Type::String => matches!(value, Value::Text(_)),
        Type::Number => matches!(value, Value::Number(_)),
        Type::Boolean => matches!(value, Value::Boolean(_)),
        Type::Array(element) => matches!(
            value,
            Value::Array(elements) if elements.iter().all(|item| accepts(element, item))
        ),
        Type::Record(_key, entry) => matches!(
            value,
            Value::Record(entries) if entries.iter().all(|(_name, item)| accepts(entry, item))
        ),
    }
}
