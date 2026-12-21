//! The parser of the type language.
//!
//! ```text
//! union   = ["|"] postfix { "|" postfix }
//! postfix = primary { "[" "]" }
//! primary = "(" union ")" | object | string | number | name
//!         | "Record" "<" union "," union ">"
//! object  = "{" [ field { (";" | ",") field } [";" | ","] ] "}"
//! field   = (identifier | string) ["?"] ":" union
//! ```

use crate::{
    parse_error::ParseError,
    types::{BLOCK_TYPE, Field, Literal, Type, is_number},
};

/// Parses the text of a type.
pub fn parse(text: &str) -> Result<Type, ParseError> {
    let (parsed, length) = parse_prefix(text)?;
    let rest = text.get(length..).unwrap_or_default().trim_start();
    rest.chars()
        .next()
        .map_or(Ok(parsed), |character| Err(unexpected(character)))
}

/// Parses the type at the start of the text, and stops at the first
/// character that cannot continue the type. Returns the type and the length
/// of its text, without the spaces after it.
pub fn parse_prefix(text: &str) -> Result<(Type, usize), ParseError> {
    let mut parser = TypeParser {
        text,
        position: 0,
        end: 0,
    };
    let parsed = parser.union()?;
    Ok((parsed, parser.end))
}

fn unexpected(character: char) -> ParseError {
    ParseError::new(format!("unexpected `{character}` in type"))
}

fn ends_too_early() -> ParseError {
    ParseError::new(String::from("the type ends too early"))
}

/// Reads a type from its text.
struct TypeParser<'text> {
    text: &'text str,
    position: usize,
    end: usize,
}

impl TypeParser<'_> {
    fn rest(&self) -> &str {
        self.text.get(self.position..).unwrap_or_default()
    }

    fn peek(&mut self) -> Option<char> {
        let rest = self.rest();
        self.position += rest.len() - rest.trim_start().len();
        self.rest().chars().next()
    }

    const fn advance(&mut self, length: usize) {
        self.position += length;
        self.end = self.position;
    }

    fn eat(&mut self, expected: char) -> bool {
        let found = self.peek() == Some(expected);
        if found {
            self.advance(expected.len_utf8());
        }
        found
    }

    fn expect(&mut self, expected: char) -> Result<(), ParseError> {
        if self.eat(expected) {
            return Ok(());
        }
        Err(self.peek().map_or_else(ends_too_early, unexpected))
    }

    fn union(&mut self) -> Result<Type, ParseError> {
        self.eat('|');
        let mut members = Vec::new();
        loop {
            let member = self.postfix()?;
            if let Type::Union(inner) = member {
                members.extend(inner);
            } else {
                members.push(member);
            }
            if !self.eat('|') {
                break;
            }
        }
        if members.len() == 1 {
            return members.pop().ok_or_else(ends_too_early);
        }
        Ok(Type::Union(members))
    }

    fn postfix(&mut self) -> Result<Type, ParseError> {
        let mut parsed = self.primary()?;
        while self.eat('[') {
            self.expect(']')?;
            parsed = Type::Array(Box::new(parsed));
        }
        Ok(parsed)
    }

    fn primary(&mut self) -> Result<Type, ParseError> {
        match self.peek() {
            Some('(') => {
                self.advance(1);
                let inner = self.union()?;
                self.expect(')')?;
                Ok(inner)
            }
            Some('{') => self.object(),
            Some(quote @ ('"' | '\'')) => Ok(Type::Literal(Literal::Text(self.string(quote)?))),
            Some(character) if character == '-' || character.is_ascii_digit() => self.number(),
            Some(character) if character == '_' || character.is_ascii_alphabetic() => self.named(),
            Some(character) => Err(unexpected(character)),
            None => Err(ends_too_early()),
        }
    }

    /// Reads a quoted string after its opening quote. A backslash keeps the
    /// next character.
    fn string(&mut self, quote: char) -> Result<String, ParseError> {
        self.advance(1);
        let mut value = String::new();
        let mut characters = self.rest().char_indices();
        while let Some((index, character)) = characters.next() {
            if character == quote {
                self.advance(index + 1);
                return Ok(value);
            }
            let kept = if character == '\\' {
                characters.next().map(|(_index, next)| next)
            } else {
                Some(character)
            };
            value.extend(kept);
        }
        Err(ends_too_early())
    }

    fn number(&mut self) -> Result<Type, ParseError> {
        let length = self
            .rest()
            .find(|character: char| !matches!(character, '-' | '.' | '0'..='9'))
            .unwrap_or_else(|| self.rest().len());
        let text = self.rest().get(..length).unwrap_or_default().to_owned();
        if !is_number(&text) {
            return Err(ParseError::new(format!("`{text}` is not a number")));
        }
        self.advance(length);
        Ok(Type::Literal(Literal::Number(text)))
    }

    fn word(&mut self) -> String {
        let length = self
            .rest()
            .find(|character: char| {
                !(character == '_' || character == '.' || character.is_ascii_alphanumeric())
            })
            .unwrap_or_else(|| self.rest().len());
        let word = self.rest().get(..length).unwrap_or_default().to_owned();
        self.advance(length);
        word
    }

    fn named(&mut self) -> Result<Type, ParseError> {
        let start = self.position;
        let word = self.word();
        if self.peek() == Some('<') {
            return self.generic(&word, start);
        }
        Ok(match word.as_str() {
            "string" => Type::String,
            "number" => Type::Number,
            "integer" => Type::Integer,
            "boolean" => Type::Boolean,
            "null" => Type::Null,
            "any" => Type::Any,
            "unknown" => Type::Unknown,
            BLOCK_TYPE => Type::Block,
            "true" => Type::Literal(Literal::Boolean(true)),
            "false" => Type::Literal(Literal::Boolean(false)),
            _ => Type::Alias(word),
        })
    }

    fn generic(&mut self, name: &str, start: usize) -> Result<Type, ParseError> {
        if name != "Record" {
            return Err(ParseError::new(format!(
                "unknown generic type `{name}`; lucash has only `Record<K, V>`"
            )));
        }
        self.expect('<')?;
        let key = self.union()?;
        if !self.eat(',') {
            let shown = self.text.get(start..).unwrap_or_default();
            let shown = shown
                .find('>')
                .and_then(|end| shown.get(..=end))
                .unwrap_or(shown);
            return Err(ParseError::new(format!(
                "`{shown}` needs a key type and a value type"
            )));
        }
        let value = self.union()?;
        self.expect('>')?;
        Ok(Type::Record(Box::new(key), Box::new(value)))
    }

    fn object(&mut self) -> Result<Type, ParseError> {
        self.expect('{')?;
        let mut fields = Vec::new();
        while !self.eat('}') {
            fields.push(self.field()?);
            if !self.eat(';') && !self.eat(',') {
                self.expect('}')?;
                break;
            }
        }
        Ok(Type::Object(fields))
    }

    fn field(&mut self) -> Result<Field, ParseError> {
        let name = match self.peek() {
            Some(quote @ ('"' | '\'')) => self.string(quote)?,
            Some(character) if character == '_' || character.is_ascii_alphabetic() => self.word(),
            Some(character) => return Err(unexpected(character)),
            None => return Err(ends_too_early()),
        };
        let optional = self.eat('?');
        self.expect(':')?;
        Ok(Field {
            name,
            value: self.union()?,
            optional,
        })
    }
}
