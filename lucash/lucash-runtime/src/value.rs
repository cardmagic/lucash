//! Runtime values of lucash expressions.

use brush_core::ShellValue;

/// A runtime value.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Value {
    /// Text.
    Text(String),
    /// A number, kept as its text.
    Number(String),
    /// `true` or `false`.
    Boolean(bool),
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
            Self::Array(_) => "an array",
            Self::Record(_) => "a record",
        }
    }

    /// Returns the bash value that holds this value.
    pub fn to_shell_value(&self) -> ShellValue {
        match self {
            Self::Text(_) | Self::Number(_) | Self::Boolean(_) => {
                ShellValue::String(self.to_text())
            }
            Self::Record(entries) => ShellValue::AssociativeArray(
                entries
                    .iter()
                    .map(|(key, value)| (key.clone(), value.to_text()))
                    .collect(),
            ),
            Self::Array(elements) => ShellValue::IndexedArray(
                (0..)
                    .zip(elements)
                    .map(|(index, element)| (index, element.to_text()))
                    .collect(),
            ),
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

    fn to_text(&self) -> String {
        match self {
            Self::Text(text) | Self::Number(text) => text.clone(),
            Self::Boolean(flag) => flag.to_string(),
            Self::Record(entries) => entries
                .iter()
                .map(|(_key, value)| value.to_text())
                .collect::<Vec<_>>()
                .join(" "),
            Self::Array(elements) => elements
                .iter()
                .map(Self::to_text)
                .collect::<Vec<_>>()
                .join(" "),
        }
    }
}
