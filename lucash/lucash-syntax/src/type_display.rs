//! The canonical text of a type: the form that errors and type tags use.

use std::fmt::{self, Display, Formatter, Write as _};

use crate::{
    signature::identifier,
    types::{BLOCK_TYPE, Field, Literal, Type},
};

impl Display for Type {
    fn fmt(&self, formatter: &mut Formatter<'_>) -> fmt::Result {
        match self {
            Self::String => formatter.write_str("string"),
            Self::Number => formatter.write_str("number"),
            Self::Integer => formatter.write_str("integer"),
            Self::Boolean => formatter.write_str("boolean"),
            Self::Null => formatter.write_str("null"),
            Self::Any => formatter.write_str("any"),
            Self::Unknown => formatter.write_str("unknown"),
            Self::Block => formatter.write_str(BLOCK_TYPE),
            Self::Literal(literal) => literal.fmt(formatter),
            Self::Array(element) if matches!(**element, Self::Union(_)) => {
                write!(formatter, "({element})[]")
            }
            Self::Array(element) => write!(formatter, "{element}[]"),
            Self::Record(key, value) => write!(formatter, "Record<{key}, {value}>"),
            Self::Object(fields) => write_object(formatter, fields),
            Self::Union(members) => write_union(formatter, members),
            Self::Alias(name) => formatter.write_str(name),
        }
    }
}

impl Display for Literal {
    fn fmt(&self, formatter: &mut Formatter<'_>) -> fmt::Result {
        match self {
            Self::Text(text) => write_quoted(formatter, text),
            Self::Number(number) => formatter.write_str(number),
            Self::Boolean(flag) => write!(formatter, "{flag}"),
        }
    }
}

fn write_union(formatter: &mut Formatter<'_>, members: &[Type]) -> fmt::Result {
    for (index, member) in members.iter().enumerate() {
        if index > 0 {
            formatter.write_str(" | ")?;
        }
        member.fmt(formatter)?;
    }
    Ok(())
}

fn write_object(formatter: &mut Formatter<'_>, fields: &[Field]) -> fmt::Result {
    if fields.is_empty() {
        return formatter.write_str("{}");
    }
    formatter.write_str("{ ")?;
    for (index, field) in fields.iter().enumerate() {
        if index > 0 {
            formatter.write_str("; ")?;
        }
        if identifier(&field.name).is_some() {
            formatter.write_str(&field.name)?;
        } else {
            write_quoted(formatter, &field.name)?;
        }
        let mark = if field.optional { "?" } else { "" };
        write!(formatter, "{mark}: {}", field.value)?;
    }
    formatter.write_str(" }")
}

fn write_quoted(formatter: &mut Formatter<'_>, text: &str) -> fmt::Result {
    formatter.write_char('"')?;
    for character in text.chars() {
        if matches!(character, '"' | '\\') {
            formatter.write_char('\\')?;
        }
        formatter.write_char(character)?;
    }
    formatter.write_char('"')
}
