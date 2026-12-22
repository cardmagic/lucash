//! The lucash expression language.

use std::{iter::Peekable, str::Chars};

pub use crate::{operators::Operator, parse_error::ParseError, template::TemplatePart};

/// A parsed lucash expression.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Expression {
    /// A string literal.
    Text(String),
    /// A string with variables in it: `"$HOME/projects"`.
    Template(Vec<TemplatePart>),
    /// A number literal, kept as its text.
    Number(String),
    /// `true` or `false`.
    Boolean(bool),
    /// `null`: no value.
    Null,
    /// An array literal.
    Array(Vec<Self>),
    /// A record literal: keys and values, in source order.
    Record(Vec<(String, Self)>),
    /// The name of a declared value or of an arrow function parameter.
    Name(String),
    /// `object.key`: a value of a record, or a property such as `length`.
    Member {
        /// The value whose member the access reads.
        object: Box<Self>,
        /// The name after the `.`.
        key: String,
    },
    /// `object[index]`: an element of an array, a value of a record, or a
    /// character of a string.
    Index {
        /// The value whose element the access reads.
        object: Box<Self>,
        /// The expression in the brackets.
        index: Box<Self>,
    },
    /// The value before `?.`. If it is `null`, the chain of accesses and
    /// calls after it gives `null`.
    Optional(Box<Self>),
    /// A method call: `receiver.method(arguments)`.
    Call {
        /// The value whose method runs.
        receiver: Box<Self>,
        /// The name of the method.
        method: String,
        /// The arguments, in source order.
        arguments: Vec<Self>,
    },
    /// `name(arguments)`: a call of a shell function or a command.
    FunctionCall {
        /// The name of the function or the command.
        name: String,
        /// The arguments, in source order.
        arguments: Vec<Self>,
    },
    /// An arrow function: `x => body`, `(a, b) => body`, or `() => body`.
    Arrow {
        /// The names of the parameters, in order.
        parameters: Vec<String>,
        /// The expression that gives the result.
        body: Box<Self>,
    },
    /// `!operand`: the other boolean.
    Not(Box<Self>),
    /// `-operand`: the number with the other sign.
    Negate(Box<Self>),
    /// `typeof operand`: the kind of the value, as a string.
    TypeOf(Box<Self>),
    /// `condition ? then : otherwise`: one of two values.
    Conditional {
        /// The boolean that chooses the value.
        condition: Box<Self>,
        /// The value if the condition is `true`.
        then: Box<Self>,
        /// The value if the condition is `false`.
        otherwise: Box<Self>,
    },
    /// `left operator right`: arithmetic, a comparison, `&&`, `||`, or
    /// `??`.
    Binary {
        /// The operator.
        operator: Operator,
        /// The expression before the operator.
        left: Box<Self>,
        /// The expression after the operator.
        right: Box<Self>,
    },
}

impl Expression {
    /// Returns the expressions directly inside this one, in source order.
    pub fn children(&self) -> Vec<&Self> {
        match self {
            Self::Template(parts) => parts
                .iter()
                .filter_map(|part| match part {
                    TemplatePart::Expression(expression) => Some(&**expression),
                    TemplatePart::Text(_) | TemplatePart::Name(_) | TemplatePart::Command(_) => {
                        None
                    }
                })
                .collect(),
            Self::Text(_) | Self::Number(_) | Self::Boolean(_) | Self::Null | Self::Name(_) => {
                Vec::new()
            }
            Self::Array(elements)
            | Self::FunctionCall {
                arguments: elements,
                ..
            } => elements.iter().collect(),
            Self::Record(entries) => entries.iter().map(|(_key, value)| value).collect(),
            Self::Call {
                receiver,
                arguments,
                ..
            } => std::iter::once(&**receiver).chain(arguments).collect(),
            Self::Arrow { body, .. }
            | Self::Not(body)
            | Self::Negate(body)
            | Self::TypeOf(body)
            | Self::Optional(body)
            | Self::Member { object: body, .. } => vec![body],
            Self::Index { object, index } => vec![object, index],
            Self::Binary { left, right, .. } => vec![left, right],
            Self::Conditional {
                condition,
                then,
                otherwise,
            } => vec![condition, then, otherwise],
        }
    }
}

/// Parses the text of one expression.
pub fn parse(text: &str) -> Result<Expression, ParseError> {
    read(text, Places::default()).map(|(expression, _places)| expression)
}

/// Returns the offset in characters of the name of each access and each
/// call after a `.` in the text of an expression, in source order.
///
/// The parser finds them, so text in quotes and the text of a command hold
/// no member, but `${ … }` in a string can.
pub fn member_offsets(text: &str) -> Result<Vec<usize>, ParseError> {
    let places = Places {
        members: Some(Vec::new()),
        names: None,
    };
    let (_expression, places) = read(text, places)?;
    Ok(offsets(text, places.members))
}

/// Returns the offset in characters of each name that the expression
/// reads, in source order: a bare name such as `host`, and the name after
/// `$` or `${` in a string, such as `host` in `"$host"`.
///
/// A name in a call of a function, such as `ping` in `ping(host)`, is not
/// a read. The name of an arrow parameter in its body is a read, so a
/// caller that wants the free names must match them by name.
pub fn name_offsets(text: &str) -> Result<Vec<usize>, ParseError> {
    let places = Places {
        members: None,
        names: Some(Vec::new()),
    };
    let (_expression, places) = read(text, places)?;
    Ok(offsets(text, places.names))
}

fn offsets(text: &str, places: Option<Vec<usize>>) -> Vec<usize> {
    let length = text.chars().count();
    places
        .unwrap_or_default()
        .into_iter()
        .map(|after| length.saturating_sub(after))
        .collect()
}

/// The places that the parser records, each as the number of characters
/// from its start to the end of the text. A `None` list records nothing.
#[derive(Default)]
pub(crate) struct Places {
    /// The start of each member name.
    pub(crate) members: Option<Vec<usize>>,
    /// The start of each name that the expression reads.
    pub(crate) names: Option<Vec<usize>>,
}

/// Parses the text of one expression, and records the places that
/// `places` asks for.
fn read(text: &str, places: Places) -> Result<(Expression, Places), ParseError> {
    if let Some(command) = text.trim_start().strip_prefix("$(") {
        return Ok((bare_command(command)?, Places::default()));
    }
    let mut parser = Parser {
        characters: text.chars().peekable(),
        members: places.members,
        names: places.names,
    };
    let expression = parser.expression()?;
    parser.skip_space();
    if let Some(character) = parser.characters.next() {
        return Err(ParseError::unexpected(character));
    }
    let recorded = Places {
        members: parser.members,
        names: parser.names,
    };
    Ok((expression, recorded))
}

/// A standalone command substitution has the same text result as a template.
fn bare_command(text: &str) -> Result<Expression, ParseError> {
    if text.starts_with('(') {
        return Err(ParseError::unexpected('$'));
    }
    let mut characters = text.chars().peekable();
    let command = crate::substitution::command(&mut characters)?;
    if let Some(character) = characters.find(|character| !character.is_whitespace()) {
        return Err(ParseError::unexpected(character));
    }
    Ok(Expression::Template(vec![TemplatePart::Command(command)]))
}

/// Reads an expression from its characters.
pub(crate) struct Parser<'text> {
    pub(crate) characters: Peekable<Chars<'text>>,
    /// For each member name, the number of characters from its start to
    /// the end of the text, when the caller asks for the places of the
    /// members.
    pub(crate) members: Option<Vec<usize>>,
    /// For each name that the expression reads, the number of characters
    /// from its start to the end of the text, when the caller asks for the
    /// places of the names.
    pub(crate) names: Option<Vec<usize>>,
}

impl Parser<'_> {
    /// Returns the number of characters from the next character to the end
    /// of the text, when the caller asks for the places of the names.
    pub(crate) fn name_place(&self) -> Option<usize> {
        self.names
            .is_some()
            .then(|| self.characters.clone().count())
    }

    /// Records the place of a name that the expression reads.
    pub(crate) fn record_name(&mut self, place: Option<usize>) {
        if let (Some(names), Some(place)) = (self.names.as_mut(), place) {
            names.push(place);
        }
    }

    /// Reads a whole expression.
    pub(crate) fn expression(&mut self) -> Result<Expression, ParseError> {
        self.conditional()
    }

    /// Reads a name: letters, digits, and `_`.
    pub(crate) fn word(&mut self) -> String {
        let mut word = String::new();
        while let Some(character) = self
            .characters
            .next_if(|character| *character == '_' || character.is_ascii_alphanumeric())
        {
            word.push(character);
        }
        word
    }

    /// Reads the character if it comes next.
    pub(crate) fn expect(&mut self, expected: char) -> Result<(), ParseError> {
        match self.characters.next() {
            Some(character) if character == expected => Ok(()),
            Some(character) => Err(ParseError::unexpected(character)),
            None => Err(ParseError::end()),
        }
    }

    /// Returns the error for the next character, or for the end of the text.
    pub(crate) fn unexpected(&mut self) -> ParseError {
        self.characters
            .next()
            .map_or_else(ParseError::end, ParseError::unexpected)
    }

    /// Skips the space before the next character.
    pub(crate) fn skip_space(&mut self) {
        while self
            .characters
            .next_if(|character| character.is_whitespace())
            .is_some()
        {}
    }
}
