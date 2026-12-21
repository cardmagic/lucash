//! Assignability of one type to another: structural, as in TypeScript.

use crate::types::{Field, Literal, Type, is_integer};

/// Returns `true` if each value of `source` is a value of `target`.
///
/// - `any` goes to each type, and each type goes to `any` and `unknown`.
/// - A union goes to a type if each of its members does. A type goes to a
///   union if it goes to one of its members.
/// - A literal goes to its primitive type, and a string literal also goes
///   to `block`. A block is text, so it goes to `string`.
/// - Arrays and records compare their elements.
/// - An object type goes to another object type if it has each field that
///   the other needs, with a type that goes to the type of that field.
/// - An alias that did not resolve goes to each type and takes each type.
pub fn assignable(source: &Type, target: &Type) -> bool {
    if matches!(source, Type::Any | Type::Alias(_))
        || matches!(target, Type::Any | Type::Unknown | Type::Alias(_))
    {
        return true;
    }
    if let Type::Union(members) = source {
        return members.iter().all(|member| assignable(member, target));
    }
    if let Type::Union(members) = target {
        return members.iter().any(|member| assignable(source, member));
    }
    one_to_one(source, target)
}

fn one_to_one(source: &Type, target: &Type) -> bool {
    match (source, target) {
        (Type::Literal(literal), _) if source == target || literal_fits(literal, target) => true,
        (Type::Array(from), Type::Array(to)) => assignable(from, to),
        (Type::Record(from_key, from), Type::Record(to_key, to)) => {
            assignable(from_key, to_key) && assignable(from, to)
        }
        (Type::Object(fields), Type::Record(_key, to)) => {
            fields.iter().all(|field| assignable(&field.value, to))
        }
        (Type::Record(_key, from), Type::Object(fields)) => fields
            .iter()
            .all(|field| field.optional && assignable(from, &field.value)),
        (Type::Object(from), Type::Object(to)) => {
            to.iter().all(|field| field_assignable(from, field))
        }
        (Type::String | Type::Block, Type::String)
        | (Type::Block, Type::Block)
        | (Type::Number | Type::Integer, Type::Number)
        | (Type::Integer, Type::Integer)
        | (Type::Boolean, Type::Boolean)
        | (Type::Null, Type::Null) => true,
        (
            Type::String
            | Type::Number
            | Type::Integer
            | Type::Boolean
            | Type::Null
            | Type::Any
            | Type::Unknown
            | Type::Block
            | Type::Literal(_)
            | Type::Array(_)
            | Type::Record(..)
            | Type::Object(_)
            | Type::Union(_)
            | Type::Alias(_),
            _,
        ) => false,
    }
}

fn literal_fits(literal: &Literal, target: &Type) -> bool {
    if let (Literal::Number(value), Type::Integer) = (literal, target) {
        return is_integer(value);
    }
    matches!(
        (literal, target),
        (Literal::Text(_), Type::String | Type::Block)
            | (Literal::Number(_), Type::Number)
            | (Literal::Boolean(_), Type::Boolean)
    )
}

/// Returns `true` if the fields of a source object give a value for the
/// target field. An optional target field takes an absent field.
fn field_assignable(from: &[Field], field: &Field) -> bool {
    from.iter()
        .find(|candidate| candidate.name == field.name)
        .map_or(field.optional, |candidate| {
            (field.optional || !candidate.optional) && assignable(&candidate.value, &field.value)
        })
}
