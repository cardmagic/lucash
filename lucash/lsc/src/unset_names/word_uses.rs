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
        return;
    };
    for piece in all_pieces(&pieces) {
        let at = place.after(text.get(..piece.start_index).unwrap_or_default());
        piece_uses(&piece.piece, at, uses);
    }
}

fn piece_uses(piece: &WordPiece, at: Place, uses: &mut Uses) {
    match piece {
        WordPiece::ParameterExpansion(expression) => parameter_uses(expression, at, uses),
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
    if let Ok(program) = crate::parse(text) {
        uses.extend(program_uses(&program, place));
    }
}

fn parameter_uses(expression: &ParameterExpr, at: Place, uses: &mut Uses) {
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
        text_uses(word, at, TextKind::Word, uses);
    }
    for text in parts.arithmetic {
        arithmetic_uses(text, at, uses);
    }
}
