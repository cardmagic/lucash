//! Checks of runtime values against lucash types.

use lucash_syntax::types::{self, Shape, Type, View};

use crate::value::Value;

impl<'value> Shape<'value> for &'value Value {
    fn view(self) -> View<'value, Self> {
        match self {
            Value::Text(text) => View::Text(text),
            Value::Number(number) => View::Number(number),
            Value::Boolean(flag) => View::Boolean(*flag),
            Value::Null => View::Null,
            Value::Array(elements) => View::Array(elements.iter().collect()),
            Value::Record(entries) => View::Record(
                entries
                    .iter()
                    .map(|(key, entry)| (key.as_str(), entry))
                    .collect(),
            ),
        }
    }
}

/// Returns `true` if the value has the type.
pub fn accepts(expected: &Type, value: &Value) -> bool {
    types::accepts(expected, value)
}
