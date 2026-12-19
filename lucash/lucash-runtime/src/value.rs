//! Runtime values of lucash expressions.

use brush_core::ShellValue;

const NESTED: &str = "nested arrays and records are not supported yet";

/// A runtime value.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Value {
    /// Text.
    Text(String),
    /// A number, kept as its text.
    Number(String),
    /// `true` or `false`.
    Boolean(bool),
    /// `null`: no value.
    Null,
    /// An array of values.
    Array(Vec<Self>),
    /// A record: keys and values, in source order.
    Record(Vec<(String, Self)>),
}

impl Value {
    /// Names the kind of the value, for error messages.
    pub const fn kind(&self) -> &'static str {
        match self {
            Self::Text(_) => "a string",
            Self::Number(_) => "a number",
            Self::Boolean(_) => "a boolean",
            Self::Null => "null",
            Self::Array(_) => "an array",
            Self::Record(_) => "a record",
        }
    }

    /// Returns the bash value that holds this value. A bash array holds only
    /// text, so an array or record inside an array or record is an error.
    /// `null` is an empty array, so `$name` gives empty text and
    /// `"${name[@]}"` gives no words.
    pub fn to_shell_value(&self) -> Result<ShellValue, String> {
        match self {
            Self::Text(_) | Self::Number(_) | Self::Boolean(_) => {
                self.scalar_text().map(ShellValue::String)
            }
            Self::Null => Ok(ShellValue::IndexedArray(std::collections::BTreeMap::new())),
            Self::Record(entries) => entries
                .iter()
                .map(|(key, value)| Ok((key.clone(), value.scalar_text()?)))
                .collect::<Result<_, String>>()
                .map(ShellValue::AssociativeArray),
            Self::Array(elements) => (0..)
                .zip(elements)
                .map(|(index, element)| Ok((index, element.scalar_text()?)))
                .collect::<Result<_, String>>()
                .map(ShellValue::IndexedArray),
        }
    }

    /// Returns the text of `$name` for this value, as in bash: the first
    /// element of an array, and empty text for a record.
    pub fn word_text(&self) -> String {
        match self {
            Self::Text(text) | Self::Number(text) => text.clone(),
            Self::Boolean(flag) => flag.to_string(),
            Self::Array(elements) => elements.first().map_or_else(String::new, Self::word_text),
            Self::Record(_) | Self::Null => String::new(),
        }
    }

    /// Returns the text of `${expression}` in a string: the text of a
    /// scalar, empty text for `null`, and the JSON text of an array or a
    /// record.
    pub fn template_text(&self) -> String {
        match self {
            Self::Text(text) | Self::Number(text) => text.clone(),
            Self::Boolean(flag) => flag.to_string(),
            Self::Null => String::new(),
            Self::Array(_) | Self::Record(_) => crate::json::text(self),
        }
    }

    /// Returns the lucash value of a bash value, or `None` for a value that is
    /// not set or is computed.
    pub fn from_shell_value(value: &ShellValue) -> Option<Self> {
        match value {
            ShellValue::String(text) => Some(Self::Text(text.clone())),
            ShellValue::IndexedArray(elements) => Some(Self::Array(
                elements.values().cloned().map(Self::Text).collect(),
            )),
            ShellValue::AssociativeArray(entries) => Some(Self::Record(
                entries
                    .iter()
                    .map(|(key, text)| (key.clone(), Self::Text(text.clone())))
                    .collect(),
            )),
            ShellValue::Unset(_) | ShellValue::Dynamic { .. } => None,
        }
    }

    fn scalar_text(&self) -> Result<String, String> {
        match self {
            Self::Text(text) | Self::Number(text) => Ok(text.clone()),
            Self::Boolean(flag) => Ok(flag.to_string()),
            Self::Null => Ok(String::new()),
            Self::Array(_) | Self::Record(_) => Err(String::from(NESTED)),
        }
    }
}
