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

    /// Returns the place of a part of the piece, such as the default value
    /// of `${name:-$other}`, or the start of the piece if the part is not
    /// in its text.
    fn place_of(self, part: &str) -> Place {
        self.text
            .find(part)
            .and_then(|start| self.text.get(..start))
            .map_or(self.at, |before| self.at.after(before))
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
/// the text as a string, so lsc parses it by itself.
pub fn substitution_uses(text: &str, place: Place, uses: &mut Uses) {
    match crate::parse(text) {
        Ok(program) => uses.extend(program_uses(&program, place)),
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
    if let Some(name) = name.filter(|_name| !parts.indirect) {
        match parts.effect {
            Effect::Read => uses.read(name, at, Form::Expansion),
            Effect::Set => uses.set(name),
        }
    }
    for word in parts.words.into_iter().chain(index) {
        text_uses(word, located.place_of(word), TextKind::Word, uses);
    }
    for text in parts.arithmetic {
        arithmetic_uses(text, located.place_of(text), uses);
    }
}
