//! The lucash type tag of a variable, and the reads that use it.
//!
//! A declared type has the tag `name:type`. The runtime checks each later
//! assignment against it. An inferred type, from a `const` or `var` without
//! a type, has the tag `name=type`. The runtime uses it only to read the
//! value, so bash can still assign any text, as to an untyped variable.

use brush_core::ShellValue;
use lucash_syntax::types::{self, Type};

use crate::{contract::convert, value::Value};

/// A type tag of a variable.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Tag<'tag> {
    /// A type that the declaration gives.
    Declared {
        /// The name of the variable.
        name: &'tag str,
        /// The text of the type.
        type_text: &'tag str,
    },
    /// The type of the first value of a declaration without a type.
    Inferred {
        /// The name of the variable.
        name: &'tag str,
        /// The text of the type.
        type_text: &'tag str,
    },
}

impl<'tag> Tag<'tag> {
    /// Parses a tag: the name, then `:` or `=`, then the type.
    pub fn parse(tag: &'tag str) -> Option<Self> {
        let split = tag.find([':', '='])?;
        let (name, rest) = tag.split_at(split);
        let mut characters = rest.chars();
        let separator = characters.next()?;
        let type_text = characters.as_str();
        Some(if separator == ':' {
            Self::Declared { name, type_text }
        } else {
            Self::Inferred { name, type_text }
        })
    }

    /// Returns the tag of an inferred type.
    pub fn inferred(name: &str, type_text: &str) -> String {
        format!("{name}={type_text}")
    }

    /// Returns the text of the type.
    pub const fn type_text(self) -> &'tag str {
        match self {
            Self::Declared { type_text, .. } | Self::Inferred { type_text, .. } => type_text,
        }
    }
}

/// Checks a new value of a variable with a tag. An inferred type allows
/// each value. A declared type uses the check of section 2.2.
pub fn check(tag: &str, value: &ShellValue) -> Result<(), String> {
    match Tag::parse(tag) {
        Some(Tag::Inferred { .. }) => Ok(()),
        Some(Tag::Declared { .. }) | None => crate::typed_value::check(tag, value),
    }
}

/// Returns the lucash value of a bash value, with the type of its tag. Text
/// that does not have the type stays text.
pub fn read(tag: Option<&str>, shell_value: &ShellValue) -> Option<Value> {
    let value = Value::from_shell_value(shell_value)?;
    let Some(type_text) = tag.and_then(Tag::parse).map(Tag::type_text) else {
        return Some(value);
    };
    if type_text == "null" {
        let empty = value == Value::Array(Vec::new());
        return Some(if empty { Value::Null } else { value });
    }
    let value = match types::parse(type_text) {
        Ok(declared) => decode(&declared, value),
        Err(_error) => value,
    };
    Some(convert(type_text, value))
}

/// Parses each element of an array or a record whose type is an array or
/// a record: bash holds it as JSON text.
fn decode(declared: &Type, value: Value) -> Value {
    match (declared, value) {
        (Type::Array(element), Value::Array(elements)) => Value::Array(
            elements
                .into_iter()
                .map(|item| decode_element(element, item))
                .collect(),
        ),
        (Type::Record(_key, entry), Value::Record(entries)) => Value::Record(
            entries
                .into_iter()
                .map(|(key, item)| (key, decode_element(entry, item)))
                .collect(),
        ),
        (_declared, value) => value,
    }
}

fn decode_element(declared: &Type, value: Value) -> Value {
    let nested = matches!(declared, Type::Array(_) | Type::Record(..));
    if let (true, Value::Text(text)) = (nested, &value) {
        return crate::json::parse(text).unwrap_or(value);
    }
    value
}
