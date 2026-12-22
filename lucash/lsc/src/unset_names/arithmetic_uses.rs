//! The reads and the sets of names in arithmetic, such as `$(( count + 1 ))`
//! or `(( i < limit ))`. Bash reads a bare name in arithmetic as the value
//! of that variable, and a name that is not set as 0.

use std::collections::BTreeMap;

use brush_parser::{
    ParserOptions,
    ast::{ArithmeticExpr, ArithmeticTarget, BinaryPredicate, ExtendedTestExpr},
    word::{WordPiece, WordPieceWithSource},
};

use super::{
    name_uses::{Form, Place, Read, Uses},
    word_uses::{TextKind, text_uses},
};

/// Adds the uses in the text of an arithmetic expression that starts at
/// `place`, or on the same line before it. Text that the arithmetic parser
/// cannot read makes the uses unreadable.
pub fn arithmetic_uses(text: &str, place: Place, uses: &mut Uses) {
    text_uses(text, place, TextKind::Word, uses);
    let Some(skeleton) = skeleton(text) else {
        uses.unreadable = true;
        return;
    };
    if skeleton.trim().is_empty() {
        return;
    }
    match brush_parser::arithmetic::parse(&skeleton) {
        Ok(expression) => Walk {
            place,
            uses,
            seen: BTreeMap::new(),
        }
        .expression(&expression),
        Err(_error) => uses.unreadable = true,
    }
}

/// Returns the text with `0` in place of each expansion, and without
/// double quotes, so that the arithmetic parser reads only the bare names.
/// Bash expands `$name` and `$( … )`, and removes the quotes, before it
/// reads the arithmetic. Returns `None` if an expansion touches a character
/// of a name, as in `total_$i`: bash then reads a name that lsc cannot
/// know.
fn skeleton(text: &str) -> Option<String> {
    brush_parser::word::parse(text, &ParserOptions::default()).map_or_else(
        |_error| Some(text.to_owned()),
        |pieces| skeleton_of(text, &pieces),
    )
}

fn skeleton_of(text: &str, pieces: &[WordPieceWithSource]) -> Option<String> {
    pieces
        .iter()
        .map(|piece| match &piece.piece {
            WordPiece::ParameterExpansion(_)
            | WordPiece::CommandSubstitution(_)
            | WordPiece::BackquotedCommandSubstitution(_)
            | WordPiece::ArithmeticExpression(_) => {
                (!touches_name(text, piece)).then(|| String::from("0"))
            }
            WordPiece::DoubleQuotedSequence(inner)
            | WordPiece::GettextDoubleQuotedSequence(inner) => skeleton_of(text, inner),
            WordPiece::Text(_)
            | WordPiece::SingleQuotedText(_)
            | WordPiece::AnsiCQuotedText(_)
            | WordPiece::TildeExpansion(_)
            | WordPiece::EscapeSequence(_) => text
                .get(piece.start_index..piece.end_index)
                .map(str::to_owned),
        })
        .collect()
}

/// Returns `true` if a character of a name comes just before or just
/// after a piece.
fn touches_name(text: &str, piece: &WordPieceWithSource) -> bool {
    let before = text
        .get(..piece.start_index)
        .and_then(|before| before.chars().next_back());
    let after = text
        .get(piece.end_index..)
        .and_then(|after| after.chars().next());
    [before, after]
        .into_iter()
        .flatten()
        .any(|character| character == '_' || character.is_ascii_alphanumeric())
}

/// Adds the uses of each operand of a number test in `[[ … ]]`, such as
/// `limit` in `[[ $count -gt limit ]]`. Bash reads these operands as
/// arithmetic.
pub fn test_uses(expression: &ExtendedTestExpr, origin: Place, uses: &mut Uses) {
    match expression {
        ExtendedTestExpr::And(left, right) | ExtendedTestExpr::Or(left, right) => {
            test_uses(left, origin, uses);
            test_uses(right, origin, uses);
        }
        ExtendedTestExpr::Not(inner) | ExtendedTestExpr::Parenthesized(inner) => {
            test_uses(inner, origin, uses);
        }
        ExtendedTestExpr::BinaryTest(predicate, left, right) if is_number_test(predicate) => {
            for word in [left, right] {
                if let Some(span) = &word.loc {
                    arithmetic_uses(&word.value, origin.inner(&span.start), uses);
                }
            }
        }
        ExtendedTestExpr::UnaryTest(..) | ExtendedTestExpr::BinaryTest(..) => {}
    }
}

const fn is_number_test(predicate: &BinaryPredicate) -> bool {
    matches!(
        predicate,
        BinaryPredicate::ArithmeticEqualTo
            | BinaryPredicate::ArithmeticNotEqualTo
            | BinaryPredicate::ArithmeticLessThan
            | BinaryPredicate::ArithmeticLessThanOrEqualTo
            | BinaryPredicate::ArithmeticGreaterThan
            | BinaryPredicate::ArithmeticGreaterThanOrEqualTo
    )
}

/// A walk of the names of one arithmetic expression, in source order.
struct Walk<'uses> {
    place: Place,
    uses: &'uses mut Uses,
    /// For each name, the number of its places that the walk passed.
    seen: BTreeMap<String, usize>,
}

impl Walk<'_> {
    fn expression(&mut self, expression: &ArithmeticExpr) {
        match expression {
            ArithmeticExpr::Literal(_) => {}
            ArithmeticExpr::Reference(target) => self.target(target, Effect::Read),
            ArithmeticExpr::UnaryOp(_operator, inner) => self.expression(inner),
            ArithmeticExpr::BinaryOp(_operator, left, right) => {
                self.expression(left);
                self.expression(right);
            }
            ArithmeticExpr::Conditional(condition, then, otherwise) => {
                self.expression(condition);
                self.expression(then);
                self.expression(otherwise);
            }
            ArithmeticExpr::Assignment(target, value) => {
                self.target(target, Effect::Set);
                self.expression(value);
            }
            ArithmeticExpr::BinaryAssignment(_operator, target, value) => {
                self.target(target, Effect::Read);
                self.expression(value);
            }
            ArithmeticExpr::UnaryAssignment(_operator, target) => {
                self.target(target, Effect::Read);
            }
        }
    }

    /// Reads or sets the name of a target, then walks its index.
    fn target(&mut self, target: &ArithmeticTarget, effect: Effect) {
        let (ArithmeticTarget::Variable(name) | ArithmeticTarget::ArrayElement(name, _)) = target;
        let skip = self.seen.entry(name.clone()).or_default();
        let read = Read {
            name: name.clone(),
            place: self.place,
            form: Form::Bare,
            skip: *skip,
        };
        *skip += 1;
        match effect {
            Effect::Read => self.uses.reads.push(read),
            Effect::Set => self.uses.set(name),
        }
        if let ArithmeticTarget::ArrayElement(_name, index) = target {
            self.expression(index);
        }
    }
}

/// What arithmetic does with a name.
#[derive(Clone, Copy)]
enum Effect {
    /// It reads the value, as in `count + 1`. An increment, such as
    /// `count++`, and a compound assignment, such as `count += 1`, read the
    /// old value first, so they need a name that is set.
    Read,
    /// It sets the name, as in `count = 1`.
    Set,
}
