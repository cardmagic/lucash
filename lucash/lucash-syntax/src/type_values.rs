//! The check of a value against a type. A runtime value and parsed JSON
//! both give a [`View`] of themselves, so one set of rules checks both.

use crate::types::{Field, Literal, Type, is_integer, is_number};

/// The parts of a value that a type check reads.
pub enum View<'value, Item> {
    /// `null`.
    Null,
    /// `true` or `false`.
    Boolean(bool),
    /// A number, as its text.
    Number(&'value str),
    /// A string.
    Text(&'value str),
    /// The elements of an array.
    Array(Vec<Item>),
    /// The keys and the values of a record.
    Record(Vec<(&'value str, Item)>),
}

/// A value that a type can check.
pub trait Shape<'value>: Copy {
    /// Returns the parts of the value.
    fn view(self) -> View<'value, Self>;
}

/// Returns `true` if the value has the type. An object type accepts a
/// record with more keys, because assignability is structural. An alias
/// that no table resolved accepts no value.
pub fn accepts<'value, S: Shape<'value>>(expected: &Type, value: S) -> bool {
    match (expected, value.view()) {
        (Type::Any | Type::Unknown, _)
        | (Type::String, View::Text(_))
        | (Type::Number, View::Number(_))
        | (Type::Boolean, View::Boolean(_))
        | (Type::Null, View::Null) => true,
        (Type::Integer, View::Number(text)) => is_integer(text),
        (Type::Block, View::Text(text)) => !text.is_empty(),
        (Type::Literal(literal), view) => literal_accepts(literal, &view),
        (Type::Union(members), _) => members.iter().any(|member| accepts(member, value)),
        (Type::Array(element), View::Array(items)) => {
            items.into_iter().all(|item| accepts(element, item))
        }
        (Type::Record(key, entry), View::Record(entries)) => entries
            .into_iter()
            .all(|(name, item)| key_fits(key, name) && accepts(entry, item)),
        (Type::Object(fields), View::Record(entries)) => {
            fields.iter().all(|field| field_fits(field, &entries))
        }
        (
            Type::String
            | Type::Number
            | Type::Integer
            | Type::Boolean
            | Type::Null
            | Type::Block
            | Type::Array(_)
            | Type::Record(..)
            | Type::Object(_)
            | Type::Alias(_),
            _,
        ) => false,
    }
}

fn literal_accepts<Item>(literal: &Literal, view: &View<'_, Item>) -> bool {
    match (literal, view) {
        (Literal::Text(expected), View::Text(text)) => expected == text,
        (Literal::Number(expected), View::Number(number)) => expected == number,
        (Literal::Boolean(expected), View::Boolean(flag)) => expected == flag,
        (Literal::Text(_) | Literal::Number(_) | Literal::Boolean(_), _) => false,
    }
}

fn field_fits<'value, S: Shape<'value>>(field: &Field, entries: &[(&str, S)]) -> bool {
    entries
        .iter()
        .find(|(name, _item)| *name == field.name)
        .map_or(field.optional, |(_name, item)| accepts(&field.value, *item))
}

/// Returns `true` if the key of a record has the key type. A key is always
/// text, so a key type takes the text rules without JSON.
fn key_fits(key_type: &Type, key: &str) -> bool {
    text_member::<NoJson>(key_type, key, None).is_some()
}

/// The JSON of a key: a key is never JSON, so no check reads it.
#[derive(Clone, Copy)]
struct NoJson;

impl Shape<'_> for NoJson {
    fn view(self) -> View<'static, Self> {
        View::Null
    }
}

/// Returns the member of the type that accepts the text: the type itself,
/// or the first member of a union that accepts it. `json` is the text as
/// parsed JSON, or `None` if the text is not JSON.
///
/// - `string`, `any`, and `unknown` take each text.
/// - `number` takes a decimal integer or a decimal fraction, with space
///   before or after it, and `boolean` takes `true` or `false`.
/// - `null` takes empty text and the text `null`.
/// - `block` takes text that is not empty: the name of a function.
/// - A literal type takes its exact text.
/// - An array, a record, or an object type takes JSON of its shape.
pub fn text_member<'types, 'value, S: Shape<'value>>(
    expected: &'types Type,
    text: &str,
    json: Option<S>,
) -> Option<&'types Type> {
    if let Type::Union(members) = expected {
        return members
            .iter()
            .find_map(|member| text_member(member, text, json));
    }
    let takes = match expected {
        Type::String | Type::Any | Type::Unknown => true,
        Type::Number => is_number(text.trim()),
        Type::Integer => is_integer(text.trim()),
        Type::Boolean => text == "true" || text == "false",
        Type::Null => text.is_empty() || text == "null",
        Type::Block => !text.is_empty(),
        Type::Literal(Literal::Text(value) | Literal::Number(value)) => value == text,
        Type::Literal(Literal::Boolean(flag)) => text == flag.to_string(),
        Type::Array(_) | Type::Record(..) | Type::Object(_) => {
            json.is_some_and(|parsed| accepts(expected, parsed))
        }
        Type::Union(_) | Type::Alias(_) => false,
    };
    takes.then_some(expected)
}
