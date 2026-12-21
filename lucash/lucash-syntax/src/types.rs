//! The lucash type language.

pub use crate::{
    assignable::assignable,
    type_aliases::{BUILT_IN_NAMES, resolve},
    type_parser::{parse, parse_prefix},
    type_values::{Shape, View, accepts, text_member},
};

/// The canonical text of the type of a parameter that gets the name of a
/// block function.
pub const BLOCK_TYPE: &str = "block";

/// A lucash type.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Type {
    /// Text.
    String,
    /// A number.
    Number,
    /// An exact signed 128-bit decimal integer.
    Integer,
    /// `true` or `false`.
    Boolean,
    /// `null`: no value.
    Null,
    /// Each value, with no checks.
    Any,
    /// Each value. A use needs a check first.
    Unknown,
    /// The name of a function that a call passes as a block: text that is
    /// not empty. The check of an argument also needs the function.
    Block,
    /// One exact value.
    Literal(Literal),
    /// An array whose elements all have the inner type.
    Array(Box<Self>),
    /// A record with keys of the first type and values of the second type.
    Record(Box<Self>, Box<Self>),
    /// A record with named fields: `{ host: string; port?: number }`.
    Object(Vec<Field>),
    /// A value of one of the member types: `A | B`.
    Union(Vec<Self>),
    /// The name of a type alias: `type Name = …`.
    Alias(String),
}

/// The value of a literal type.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Literal {
    /// A string, such as `"web1"`.
    Text(String),
    /// A number, kept as its text, such as `8080`.
    Number(String),
    /// `true` or `false`.
    Boolean(bool),
}

/// One field of an object type.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Field {
    /// The key of the field.
    pub name: String,
    /// The type of the value.
    pub value: Type,
    /// `true` if a record can omit the field: `port?: number`.
    pub optional: bool,
}

impl Type {
    /// Returns the members of a union, or the type itself.
    pub fn members(&self) -> &[Self] {
        match self {
            Self::Union(members) => members,
            Self::String
            | Self::Number
            | Self::Integer
            | Self::Boolean
            | Self::Null
            | Self::Any
            | Self::Unknown
            | Self::Block
            | Self::Literal(_)
            | Self::Array(_)
            | Self::Record(..)
            | Self::Object(_)
            | Self::Alias(_) => std::slice::from_ref(self),
        }
    }

    /// Returns each alias name in the type, at each depth, in source order.
    pub fn alias_names(&self) -> Vec<&str> {
        match self {
            Self::Alias(name) => vec![name.as_str()],
            Self::Array(element) => element.alias_names(),
            Self::Record(key, value) => [key.alias_names(), value.alias_names()].concat(),
            Self::Object(fields) => fields
                .iter()
                .flat_map(|field| field.value.alias_names())
                .collect(),
            Self::Union(members) => members.iter().flat_map(Self::alias_names).collect(),
            Self::String
            | Self::Number
            | Self::Integer
            | Self::Boolean
            | Self::Null
            | Self::Any
            | Self::Unknown
            | Self::Block
            | Self::Literal(_) => Vec::new(),
        }
    }

    /// Names the values of the type, for error messages: `a number`,
    /// `null`, `"web1" | "db1"`, or `a number[]`.
    pub fn noun(&self) -> String {
        match self {
            Self::String => String::from("a string"),
            Self::Number => String::from("a number"),
            Self::Integer => String::from("an integer"),
            Self::Boolean => String::from("a boolean"),
            Self::Block => String::from("a block"),
            Self::Null | Self::Any | Self::Unknown | Self::Literal(_) | Self::Union(_) => {
                self.to_string()
            }
            Self::Array(_) | Self::Alias(_) => {
                let text = self.to_string();
                let article =
                    if text.starts_with(['a', 'e', 'i', 'o', 'u', 'A', 'E', 'I', 'O', 'U']) {
                        "an"
                    } else {
                        "a"
                    };
                format!("{article} {text}")
            }
            Self::Record(..) | Self::Object(_) => format!("a {self}"),
        }
    }

    /// Returns `true` for an array, a record, or an object type: a type
    /// whose text form is JSON.
    pub const fn is_structured(&self) -> bool {
        matches!(self, Self::Array(_) | Self::Record(..) | Self::Object(_))
    }

    /// Returns `true` if text of each form converts to the type, so that a
    /// check of the text can never fail: `string`, `any`, `unknown`, and a
    /// union with one of them.
    pub fn accepts_all_text(&self) -> bool {
        self.members()
            .iter()
            .any(|member| matches!(member, Self::String | Self::Any | Self::Unknown))
    }
}

/// Returns `true` if the text is a decimal integer or a decimal fraction,
/// with an optional sign.
pub fn is_number(text: &str) -> bool {
    let unsigned = text.strip_prefix(['-', '+']).unwrap_or(text);
    let (whole, fraction) = unsigned.split_once('.').unwrap_or((unsigned, "0"));
    is_digits(whole) && is_digits(fraction)
}

/// Returns whether the text is a signed decimal integer in the exact i128 range.
/// A fractional spelling such as `2.0` is not an integer literal.
pub fn is_integer(text: &str) -> bool {
    let unsigned = text.strip_prefix(['-', '+']).unwrap_or(text);
    is_digits(unsigned) && text.parse::<i128>().is_ok()
}

fn is_digits(text: &str) -> bool {
    !text.is_empty() && text.bytes().all(|byte| byte.is_ascii_digit())
}
