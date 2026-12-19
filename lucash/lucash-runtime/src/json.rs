//! JSON text for lucash values: the form of a nested value in a bash word,
//! of `${name@J}`, and of the text that converts to an array or a record.

use std::fmt::Write as _;

use lucash_lv::json::Json;

use crate::value::Value;

/// Parses JSON text into a value. A JSON number keeps its text.
pub fn parse(text: &str) -> Result<Value, String> {
    Json::parse(text).map(|json| value_of(&json))
}

fn value_of(json: &Json) -> Value {
    match json {
        Json::Null => Value::Null,
        Json::Bool(flag) => Value::Boolean(*flag),
        Json::Number(number) => Value::Number(number.clone()),
        Json::Text(text) => Value::Text(text.clone()),
        Json::List(items) => Value::Array(items.iter().map(value_of).collect()),
        Json::Object(fields) => Value::Record(
            fields
                .iter()
                .map(|(key, field)| (key.clone(), value_of(field)))
                .collect(),
        ),
    }
}

/// Returns the JSON text of a value, with no spaces.
pub fn text(value: &Value) -> String {
    let mut json = String::new();
    write_value(&mut json, value);
    json
}

fn write_value(json: &mut String, value: &Value) {
    match value {
        Value::Text(text) => write_string(json, text),
        Value::Number(number) => json.push_str(number),
        Value::Boolean(flag) => json.push_str(if *flag { "true" } else { "false" }),
        Value::Null => json.push_str("null"),
        Value::Array(elements) => {
            json.push('[');
            for (index, element) in elements.iter().enumerate() {
                if index > 0 {
                    json.push(',');
                }
                write_value(json, element);
            }
            json.push(']');
        }
        Value::Record(entries) => {
            json.push('{');
            for (index, (key, entry)) in entries.iter().enumerate() {
                if index > 0 {
                    json.push(',');
                }
                write_string(json, key);
                json.push(':');
                write_value(json, entry);
            }
            json.push('}');
        }
    }
}

fn write_string(json: &mut String, text: &str) {
    json.push('"');
    for character in text.chars() {
        match character {
            '"' => json.push_str("\\\""),
            '\\' => json.push_str("\\\\"),
            '\n' => json.push_str("\\n"),
            '\r' => json.push_str("\\r"),
            '\t' => json.push_str("\\t"),
            control if u32::from(control) < 0x20 => {
                let _ = write!(json, "\\u{:04x}", u32::from(control));
            }
            other => json.push(other),
        }
    }
    json.push('"');
}
