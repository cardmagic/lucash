//! The reads and the sets of names in arithmetic, such as `$(( count + 1 ))`
//! or `(( i < limit ))`. Bash reads a bare name in arithmetic as the value
//! of that variable, and a name that is not set as 0.

use brush_parser::{
    ParserOptions,
    ast::{ArithmeticExpr, ArithmeticTarget},
    word::WordPiece,
};

use super::{
    name_uses::{Form, Place, Uses},
    word_uses::{TextKind, text_uses},
};

/// Adds the uses in the text of an arithmetic expression that starts at
/// `place`, or on the same line before it.
pub fn arithmetic_uses(text: &str, place: Place, uses: &mut Uses) {
    text_uses(text, place, TextKind::Word, uses);
    if let Ok(expression) = brush_parser::arithmetic::parse(&skeleton(text)) {
        expression_uses(&expression, place, uses);
    }
}

/// Returns the text with `0` in place of each expansion, so that the
/// arithmetic parser reads only the bare names. Bash expands `$name` and
/// `$( … )` before it reads the arithmetic.
fn skeleton(text: &str) -> String {
    let Ok(pieces) = brush_parser::word::parse(text, &ParserOptions::default()) else {
        return text.to_owned();
    };
    pieces
        .iter()
        .map(|piece| match &piece.piece {
            WordPiece::ParameterExpansion(_)
            | WordPiece::CommandSubstitution(_)
            | WordPiece::BackquotedCommandSubstitution(_)
            | WordPiece::ArithmeticExpression(_) => "0",
            WordPiece::Text(_)
            | WordPiece::SingleQuotedText(_)
            | WordPiece::AnsiCQuotedText(_)
            | WordPiece::DoubleQuotedSequence(_)
            | WordPiece::GettextDoubleQuotedSequence(_)
            | WordPiece::TildeExpansion(_)
            | WordPiece::EscapeSequence(_) => text
                .get(piece.start_index..piece.end_index)
                .unwrap_or_default(),
        })
        .collect()
}

fn expression_uses(expression: &ArithmeticExpr, place: Place, uses: &mut Uses) {
    match expression {
        ArithmeticExpr::Literal(_) => {}
        ArithmeticExpr::Reference(target) => {
            let name = target_uses(target, place, uses);
            uses.read(name, place, Form::Bare);
        }
        ArithmeticExpr::UnaryOp(_operator, inner) => expression_uses(inner, place, uses),
        ArithmeticExpr::BinaryOp(_operator, left, right) => {
            expression_uses(left, place, uses);
            expression_uses(right, place, uses);
        }
        ArithmeticExpr::Conditional(condition, then, otherwise) => {
            expression_uses(condition, place, uses);
            expression_uses(then, place, uses);
            expression_uses(otherwise, place, uses);
        }
        ArithmeticExpr::Assignment(target, value)
        | ArithmeticExpr::BinaryAssignment(_, target, value) => {
            let name = target_uses(target, place, uses);
            uses.set(name);
            expression_uses(value, place, uses);
        }
        ArithmeticExpr::UnaryAssignment(_operator, target) => {
            let name = target_uses(target, place, uses);
            uses.set(name);
        }
    }
}

/// Adds the uses in the index of a target, and returns the name of the
/// target.
fn target_uses<'target>(
    target: &'target ArithmeticTarget,
    place: Place,
    uses: &mut Uses,
) -> &'target str {
    match target {
        ArithmeticTarget::Variable(name) => name,
        ArithmeticTarget::ArrayElement(name, index) => {
            expression_uses(index, place, uses);
            name
        }
    }
}
