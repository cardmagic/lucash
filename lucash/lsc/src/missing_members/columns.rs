//! The places of the member names in the text of an expression. The parser
//! of expressions keeps no places, so this scan reads the text again with
//! the same rules for quotes: text in quotes holds no member, except in
//! `${…}`, and the text of a command in `$(…)` holds no member.

/// Returns the offset in characters of each member name in the text, in
/// source order: the name after each `.` that the parser reads as an
/// access or a call.
pub fn member_offsets(text: &str) -> Vec<usize> {
    let mut scan = Scan {
        characters: text.chars().collect(),
        at: 0,
        found: Vec::new(),
    };
    scan.code(Ending::Text);
    scan.found
}

/// The kind of a string in double quotes.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Quoted {
    /// A lucash string: `${…}` in it is code.
    Lucash,
    /// A string in a command: it holds no code.
    Shell,
}

/// Where a part of code ends.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Ending {
    /// At the end of the text.
    Text,
    /// At the `}` that closes a `${`.
    Brace,
}

struct Scan {
    characters: Vec<char>,
    at: usize,
    found: Vec<usize>,
}

impl Scan {
    fn next(&mut self) -> Option<char> {
        let character = self.characters.get(self.at).copied();
        self.at += 1;
        character
    }

    fn peek(&self) -> Option<char> {
        self.characters.get(self.at).copied()
    }

    /// Reads code up to its ending, and keeps the offset of each name after
    /// a `.`. A `{` and its `}` in the code do not end it.
    fn code(&mut self, ending: Ending) {
        let mut depth = 0_usize;
        while let Some(character) = self.next() {
            match character {
                '\'' => self.single_quoted(),
                '"' => self.double_quoted(Quoted::Lucash),
                '$' if self.peek() == Some('(') => self.command(),
                '{' => depth += 1,
                '}' if depth == 0 && ending == Ending::Brace => return,
                '}' => depth = depth.saturating_sub(1),
                '.' if self.peek().is_some_and(starts_name) => self.found.push(self.at),
                _other => {}
            }
        }
    }

    fn single_quoted(&mut self) {
        while self.next().is_some_and(|character| character != '\'') {}
    }

    /// Reads text in double quotes after its `"`. In a lucash string, `${`
    /// starts code.
    fn double_quoted(&mut self, quoted: Quoted) {
        while let Some(character) = self.next() {
            match character {
                '"' => return,
                '\\' => self.at += 1,
                '$' if self.peek() == Some('(') => self.command(),
                '$' if self.peek() == Some('{') && quoted == Quoted::Lucash => {
                    self.at += 1;
                    self.code(Ending::Brace);
                }
                _other => {}
            }
        }
    }

    /// Reads a command after its `$`, up to the `)` that closes its `(`.
    fn command(&mut self) {
        self.at += 1;
        let mut depth = 1_usize;
        while let Some(character) = self.next() {
            match character {
                '\'' => self.single_quoted(),
                '"' => self.double_quoted(Quoted::Shell),
                '\\' => self.at += 1,
                '(' => depth += 1,
                ')' if depth == 1 => return,
                ')' => depth = depth.saturating_sub(1),
                _other => {}
            }
        }
    }
}

/// Returns `true` if a name can start with the character, as the parser
/// reads a name after a `.`.
const fn starts_name(character: char) -> bool {
    character == '_' || character.is_ascii_alphabetic()
}
