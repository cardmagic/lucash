//! The check of literal text against a type, with the conversion rules of
//! the runtime (section 5.3 of the spec).

use lucash_lv::json::Json;
use lucash_syntax::types::{Shape, Type, View, text_member};

/// Parsed JSON, as a value that a type can check.
#[derive(Clone, Copy)]
struct JsonShape<'value>(&'value Json);

impl<'value> Shape<'value> for JsonShape<'value> {
    fn view(self) -> View<'value, Self> {
        match self.0 {
            Json::Null => View::Null,
            Json::Bool(flag) => View::Boolean(*flag),
            Json::Number(number) => View::Number(number),
            Json::Text(text) => View::Text(text),
            Json::List(items) => View::Array(items.iter().map(JsonShape).collect()),
            Json::Object(fields) => View::Record(
                fields
                    .iter()
                    .map(|(key, value)| (key.as_str(), JsonShape(value)))
                    .collect(),
            ),
        }
    }
}

/// Returns the reason why literal text does not convert to the type, or
/// `None` if it converts.
pub fn mismatch(expected: &Type, text: &str) -> Option<String> {
    let json = expected
        .members()
        .iter()
        .any(Type::is_structured)
        .then(|| Json::parse(text).ok())
        .flatten();
    if text_member(expected, text, json.as_ref().map(JsonShape)).is_some() {
        return None;
    }
    let only_json = expected.members().iter().all(Type::is_structured);
    if only_json && json.is_none() {
        return Some(format!("\"{text}\" is not JSON text"));
    }
    Some(format!("\"{text}\" is not {}", expected.noun()))
}
