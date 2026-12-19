//! Runtime values of lucash expressions.

use brush_core::ShellValue;

/// A runtime value.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Value {
    /// Text.
    Text(String),
    /// An array of values.
    Array(Vec<Self>),
}

impl Value {
    /// Returns the bash value that holds this value.
    pub fn to_shell_value(&self) -> ShellValue {
        match self {
            Self::Text(text) => ShellValue::String(text.clone()),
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
            Self::Text(text) => text.clone(),
            Self::Array(elements) => elements
                .iter()
                .map(Self::to_text)
                .collect::<Vec<_>>()
                .join(" "),
        }
    }
}
