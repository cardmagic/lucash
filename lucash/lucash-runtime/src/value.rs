//! Runtime values of lucash expressions.

use brush_core::ShellValue;

/// A runtime value.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Value {
    /// Text.
    Text(String),
    /// A number, kept as its text.
    Number(String),
    /// An array of values.
    Array(Vec<Self>),
    /// A record: keys and values, in source order.
    Record(Vec<(String, Self)>),
}

impl Value {
    /// Returns the bash value that holds this value.
    pub fn to_shell_value(&self) -> ShellValue {
        match self {
            Self::Text(text) | Self::Number(text) => ShellValue::String(text.clone()),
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

    fn to_text(&self) -> String {
        match self {
            Self::Text(text) | Self::Number(text) => text.clone(),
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
