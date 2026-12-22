//! The reads and the sets of names in the text of one word or one heredoc
//! body: parameter expansions, command substitutions, and arithmetic.

use brush_parser::{
    ParserOptions,
    word::{ParameterExpr, WordPiece},
};

use super::{
    arithmetic_uses::arithmetic_uses,
    expansion_parts::{Effect, named, parts},
    name_uses::{Form, Place, Uses, program_uses},
};
use crate::expansions::all_pieces;

/// How bash reads a text.
#[derive(Clone, Copy)]
pub enum TextKind {
    /// A word of a command, a test, a loop, or a redirect.
    Word,
    /// The body of a heredoc, where quotes are plain characters.
    HereDoc,
}

/// Adds the uses in a text that starts at `place`.
pub fn text_uses(text: &str, place: Place, kind: TextKind, uses: &mut Uses) {
    let options = ParserOptions::default();
    let parsed = match kind {
        TextKind::Word => brush_parser::word::parse(text, &options),
        TextKind::HereDoc => brush_parser::word::parse_heredoc(text, &options),
    };
    let Ok(pieces) = parsed else {
        uses.unreadable = true;
        return;
    };
    for piece in all_pieces(&pieces) {
        let at = place.after(text.get(..piece.start_index).unwrap_or_default());
        let piece_text = text
            .get(piece.start_index..piece.end_index)
            .unwrap_or_default();
        piece_uses(&piece.piece, Located::new(piece_text, at), uses);
    }
}

/// The text of a piece of a word, and the place where it starts.
#[derive(Clone, Copy)]
struct Located<'text> {
    text: &'text str,
    at: Place,
}

impl<'text> Located<'text> {
    const fn new(text: &'text str, at: Place) -> Self {
        Self { text, at }
    }

    /// Returns a cursor after the name of the expansion, so that a part
    /// with the letters of the name does not take the place of the name.
    fn cursor(self, name: &str) -> Cursor<'text> {
        let from = self.text.find(name).map_or(0, |start| start + name.len());
        Cursor {
            located: self,
            from,
        }
    }
}

/// The parts of an expansion, in source order, such as the index, the
/// pattern, and the replacement of `${name[$i]/$old/$new}`.
struct Cursor<'text> {
    located: Located<'text>,
    /// The byte offset in the text of the piece after the last part.
    from: usize,
}

impl Cursor<'_> {
    /// Returns the place of the next part, or the start of the piece if
    /// the part is not in its text. Each part starts after the part before
    /// it, so two parts with the same text get two places.
    fn place_of(&mut self, part: &str) -> Place {
        let Located { text, at } = self.located;
        let Some(start) = text
            .get(self.from..)
            .and_then(|rest| rest.find(part))
            .map(|found| self.from + found)
        else {
            return at;
        };
        self.from = start + part.len();
        text.get(..start).map_or(at, |before| at.after(before))
    }
}

fn piece_uses(piece: &WordPiece, located: Located<'_>, uses: &mut Uses) {
    let at = located.at;
    match piece {
        WordPiece::ParameterExpansion(expression) => parameter_uses(expression, located, uses),
        WordPiece::CommandSubstitution(text) => substitution_uses(text, at.after("$("), uses),
        WordPiece::BackquotedCommandSubstitution(text) => {
            substitution_uses(text, at.after("`"), uses);
        }
        WordPiece::ArithmeticExpression(expression) => {
            arithmetic_uses(&expression.value, at, uses);
        }
        WordPiece::Text(_)
        | WordPiece::SingleQuotedText(_)
        | WordPiece::AnsiCQuotedText(_)
        | WordPiece::DoubleQuotedSequence(_)
        | WordPiece::GettextDoubleQuotedSequence(_)
        | WordPiece::TildeExpansion(_)
        | WordPiece::EscapeSequence(_) => {}
    }
}

/// Adds the uses in the text of a command substitution. The parser keeps
/// the text as a string, so lsc parses it by itself. The substitution runs
/// in a subshell, so its sets count only for its own reads.
pub fn substitution_uses(text: &str, place: Place, uses: &mut Uses) {
    match crate::parse(text) {
        Ok(program) => {
            let inner = program_uses(&program, place, uses.pipeline);
            uses.extend(inner.closed());
        }
        Err(_error) => uses.unreadable = true,
    }
}

fn parameter_uses(expression: &ParameterExpr, located: Located<'_>, uses: &mut Uses) {
    let at = located.at;
    if let ParameterExpr::MemberKeys { variable_name, .. } = expression {
        uses.read(variable_name, at, Form::Expansion);
        return;
    }
    let Some(parts) = parts(expression) else {
        return;
    };
    let (name, index) = named(parts.parameter);
    if let Some(name) = name {
        match (parts.indirect, parts.effect) {
            (true, _) | (false, Effect::Read) => uses.read(name, at, Form::Expansion),
            (false, Effect::Set) => uses.set(name),
        }
    }
    let mut cursor = located.cursor(name.unwrap_or_default());
    for word in index.into_iter().chain(parts.words) {
        text_uses(word, cursor.place_of(word), TextKind::Word, uses);
    }
    for text in parts.arithmetic {
        arithmetic_uses(text, cursor.place_of(text), uses);
    }
}
