//! The lucash type language.

use crate::expression::ParseError;

/// A lucash type.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Type {
    /// Text.
    String,
    /// A number.
    Number,
    /// `true` or `false`.
    Boolean,
    /// An array whose elements all have the inner type.
    Array(Box<Self>),
    /// A record with keys of the first type and values of the second type.
    Record(Box<Self>, Box<Self>),
}

/// Parses the text of a type.
pub fn parse(text: &str) -> Result<Type, ParseError> {
    let text = text.trim();
    if let Some(element) = text.strip_suffix("[]") {
        return Ok(Type::Array(Box::new(parse(element)?)));
    }
    if let Some(arguments) = text
        .strip_prefix("Record<")
        .and_then(|rest| rest.strip_suffix('>'))
    {
        let (key, value) = arguments.split_once(',').ok_or_else(|| {
            ParseError::new(format!("`{text}` needs a key type and a value type"))
        })?;
        return Ok(Type::Record(Box::new(parse(key)?), Box::new(parse(value)?)));
    }
    match text {
        "string" => Ok(Type::String),
        "number" => Ok(Type::Number),
        "boolean" => Ok(Type::Boolean),
        _ => Err(ParseError::new(format!("unknown type `{text}`"))),
    }
}
