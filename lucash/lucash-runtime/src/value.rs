//! Runtime values of lucash expressions.

use brush_core::ShellValue;
use lucash_syntax::{
    members::Kind,
    operators::{Operator, Scalar, compare},
};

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
        match self.member_kind() {
            Some(kind) => kind.noun(),
            None => "null",
        }
    }

    /// Returns the kind of the value in the table of built-in members, or
    /// `None` for `null`, which has no members.
    pub const fn member_kind(&self) -> Option<Kind> {
        match self {
            Self::Text(_) => Some(Kind::String),
            Self::Number(_) => Some(Kind::Number),
            Self::Boolean(_) => Some(Kind::Boolean),
            Self::Null => None,
            Self::Array(_) => Some(Kind::Array),
            Self::Record(_) => Some(Kind::Record),
        }
    }

    /// Returns the bash value that holds this value. An array or a record
    /// inside an array or a record goes into its bash element as JSON text.
    /// `null` is an empty array, so `$name` gives empty text and
    /// `"${name[@]}"` gives no words.
    pub fn to_shell_value(&self) -> ShellValue {
        match self {
            Self::Text(_) | Self::Number(_) | Self::Boolean(_) => {
                ShellValue::String(self.element_text())
            }
            Self::Null => ShellValue::IndexedArray(std::collections::BTreeMap::new()),
            Self::Record(entries) => ShellValue::AssociativeArray(
                entries
                    .iter()
                    .map(|(key, value)| (key.clone(), value.element_text()))
                    .collect(),
            ),
            Self::Array(elements) => ShellValue::IndexedArray(
                (0..)
                    .zip(elements)
                    .map(|(index, element)| (index, element.element_text()))
                    .collect(),
            ),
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

    /// Returns the text of this value in `${expression}` and in one bash
    /// element: the text of a scalar, empty text for `null`, and the JSON
    /// text of an array or a record.
    pub fn element_text(&self) -> String {
        match self {
            Self::Text(text) | Self::Number(text) => text.clone(),
            Self::Boolean(flag) => flag.to_string(),
            Self::Null => String::new(),
            Self::Array(_) | Self::Record(_) => crate::json::text(self),
        }
    }

    /// Returns the scalar of a string, a number, a boolean, or `null`.
    pub fn scalar(&self) -> Option<Scalar<'_>> {
        match self {
            Self::Text(text) => Some(Scalar::Text(text)),
            Self::Number(number) => Some(Scalar::Number(number)),
            Self::Boolean(flag) => Some(Scalar::Boolean(*flag)),
            Self::Null => Some(Scalar::Null),
            Self::Array(_) | Self::Record(_) => None,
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
}

/// Returns `true` if two values are equal by the rules of `==`. Two arrays
/// are equal if their elements are equal in order. Two records are equal if
/// they have the same keys with equal values.
pub fn equal(left: &Value, right: &Value) -> bool {
    match (left, right) {
        (Value::Array(left_elements), Value::Array(right_elements)) => {
            left_elements.len() == right_elements.len()
                && left_elements
                    .iter()
                    .zip(right_elements)
                    .all(|(left_element, right_element)| equal(left_element, right_element))
        }
        (Value::Record(left_entries), Value::Record(right_entries)) => {
            left_entries.len() == right_entries.len()
                && left_entries.iter().all(|(key, value)| {
                    right_entries
                        .iter()
                        .any(|(other_key, other)| key == other_key && equal(value, other))
                })
        }
        _ => match (left.scalar(), right.scalar()) {
            (Some(left_scalar), Some(right_scalar)) => {
                compare(Operator::Equal, left_scalar, right_scalar) == Ok(true)
            }
            _ => false,
        },
    }
}
