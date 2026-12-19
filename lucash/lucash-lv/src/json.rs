//! A small JSON reader for the answers of the module proxy and the
//! checksum log.

use std::{iter::Peekable, str::Chars};

const NOT_JSON: &str = "not valid JSON";

/// The deepest nesting of arrays and objects that the reader takes.
const DEPTH: usize = 64;

/// A JSON value. A number keeps its text.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Json {
    /// `null`.
    Null,
    /// `true` or `false`.
    Bool(bool),
    /// A number, as its text.
    Number(String),
    /// A string.
    Text(String),
    /// An array.
    List(Vec<Self>),
    /// An object, with its fields in order.
    Object(Vec<(String, Self)>),
}

impl Json {
    /// Parses JSON text.
    pub fn parse(text: &str) -> Result<Self, String> {
        let mut reader = Reader {
            chars: text.chars().peekable(),
            depth: 0,
        };
        let value = reader.value();
        reader.space();
        match (value, reader.chars.next()) {
            (Some(value), None) => Ok(value),
            (Some(_) | None, _) => Err(String::from(NOT_JSON)),
        }
    }

    /// Returns the field of an object with a name.
    pub fn get(&self, name: &str) -> Option<&Self> {
        let Self::Object(fields) = self else {
            return None;
        };
        fields
            .iter()
            .find(|(key, _value)| key == name)
            .map(|(_key, value)| value)
    }

    /// Returns the text of a string.
    pub fn as_str(&self) -> Option<&str> {
        let Self::Text(text) = self else {
            return None;
        };
        Some(text)
    }

    /// Returns a number that is a whole number from 0 up.
    pub fn as_u64(&self) -> Option<u64> {
        let Self::Number(text) = self else {
            return None;
        };
        if text.bytes().all(|byte| byte.is_ascii_digit()) {
            text.parse().ok()
        } else {
            None
        }
    }

    /// Returns the values of an array.
    pub fn as_list(&self) -> Option<&[Self]> {
        let Self::List(values) = self else {
            return None;
        };
        Some(values)
    }
}

struct Reader<'text> {
    chars: Peekable<Chars<'text>>,
    depth: usize,
}

impl Reader<'_> {
    fn space(&mut self) {
        while self
            .chars
            .next_if(|character| matches!(character, ' ' | '\t' | '\n' | '\r'))
            .is_some()
        {}
    }

    fn value(&mut self) -> Option<Json> {
        self.space();
        match *self.chars.peek()? {
            '{' => self.nested(Self::object),
            '[' => self.nested(Self::list),
            '"' => self.text().map(Json::Text),
            't' => self.word("true", Json::Bool(true)),
            'f' => self.word("false", Json::Bool(false)),
            'n' => self.word("null", Json::Null),
            '-' | '0'..='9' => Some(self.number()),
            _ => None,
        }
    }

    fn nested(&mut self, read: fn(&mut Self) -> Option<Json>) -> Option<Json> {
        self.depth += 1;
        let value = (self.depth <= DEPTH).then(|| read(self)).flatten();
        self.depth -= 1;
        value
    }

    fn object(&mut self) -> Option<Json> {
        self.chars.next();
        let mut fields = Vec::new();
        if self.closes('}') {
            return Some(Json::Object(fields));
        }
        loop {
            self.space();
            let key = self.text()?;
            self.space();
            self.chars.next_if_eq(&':')?;
            fields.push((key, self.value()?));
            if self.closes('}') {
                return Some(Json::Object(fields));
            }
            self.chars.next_if_eq(&',')?;
        }
    }

    fn list(&mut self) -> Option<Json> {
        self.chars.next();
        let mut values = Vec::new();
        if self.closes(']') {
            return Some(Json::List(values));
        }
        loop {
            values.push(self.value()?);
            if self.closes(']') {
                return Some(Json::List(values));
            }
            self.chars.next_if_eq(&',')?;
        }
    }

    /// Takes the closing character after spaces, if it is next.
    fn closes(&mut self, close: char) -> bool {
        self.space();
        self.chars.next_if_eq(&close).is_some()
    }

    fn word(&mut self, word: &str, value: Json) -> Option<Json> {
        word.chars()
            .all(|expected| self.chars.next_if_eq(&expected).is_some())
            .then_some(value)
    }

    fn number(&mut self) -> Json {
        let mut text = String::new();
        while let Some(character) = self
            .chars
            .next_if(|character| "+-.eE0123456789".contains(*character))
        {
            text.push(character);
        }
        Json::Number(text)
    }

    fn text(&mut self) -> Option<String> {
        self.chars.next_if_eq(&'"')?;
        let mut text = String::new();
        loop {
            match self.chars.next()? {
                '"' => return Some(text),
                '\\' => text.push(self.escape()?),
                control if control < ' ' => return None,
                character => text.push(character),
            }
        }
    }

    fn escape(&mut self) -> Option<char> {
        match self.chars.next()? {
            '"' => Some('"'),
            '\\' => Some('\\'),
            '/' => Some('/'),
            'b' => Some('\u{8}'),
            'f' => Some('\u{c}'),
            'n' => Some('\n'),
            'r' => Some('\r'),
            't' => Some('\t'),
            'u' => self.unicode(),
            _ => None,
        }
    }

    /// Reads `\uXXXX`, and a second `\uXXXX` after a high surrogate.
    fn unicode(&mut self) -> Option<char> {
        let first = self.hex4()?;
        if !(0xd800..0xdc00).contains(&first) {
            return char::from_u32(first);
        }
        self.chars.next_if_eq(&'\\')?;
        self.chars.next_if_eq(&'u')?;
        let second = self.hex4()?;
        if !(0xdc00..0xe000).contains(&second) {
            return None;
        }
        char::from_u32(0x10000 + ((first - 0xd800) << 10) + (second - 0xdc00))
    }

    fn hex4(&mut self) -> Option<u32> {
        (0..4).try_fold(0, |value, _index| {
            let digit = self.chars.next()?.to_digit(16)?;
            Some(value * 16 + digit)
        })
    }
}
