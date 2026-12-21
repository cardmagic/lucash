//! The number of words that the arguments of a call give, when lsc knows
//! it before the script runs.

use brush_parser::{
    ParserOptions,
    ast::{CommandPrefixOrSuffixItem, SimpleCommand},
    word::{
        BraceExpressionOrText, Parameter, ParameterExpr, ParameterTransformOp, SpecialParameter,
        WordPiece, WordPieceWithSource,
    },
};

use crate::expansions::{conditional_word, indirect};

/// The characters that start a pattern in text outside quotes.
const PATTERN_CHARACTERS: [char; 4] = ['*', '?', '[', '('];

/// Returns the number of words that the arguments of a command give, or
/// `None` if an argument can give zero words or more than one word. A
/// redirect gives no word, and a process substitution gives one word.
pub fn known_count(command: &SimpleCommand) -> Option<usize> {
    command
        .suffix
        .iter()
        .flat_map(|suffix| suffix.0.iter())
        .map(|item| match item {
            CommandPrefixOrSuffixItem::Word(word)
            | CommandPrefixOrSuffixItem::AssignmentWord(_, word) => {
                gives_one_word(&word.value).then_some(1)
            }
            CommandPrefixOrSuffixItem::ProcessSubstitution(..) => Some(1),
            CommandPrefixOrSuffixItem::IoRedirect(_) => Some(0),
        })
        .sum()
}

/// Returns `true` if a word always gives exactly one word: literal text,
/// text in quotes, and expansions in double quotes that give one value.
/// An indirect expansion, such as `"${!name}"`, can name `@`, so lsc
/// does not know its number of words.
fn gives_one_word(word: &str) -> bool {
    let text = word.trim_end_matches('\r');
    indirect(text).is_empty()
        && !has_brace_expansion(text)
        && brush_parser::word::parse(text, &ParserOptions::default())
            .is_ok_and(|pieces| pieces.iter().all(|piece| unquoted_one_word(&piece.piece)))
}

/// Returns `true` if a word has a brace expansion outside quotes, such as
/// `{web,db}` or `web{1..3}`. Braces without a comma or a range, such as
/// `{web}`, stay text.
fn has_brace_expansion(word: &str) -> bool {
    match brush_parser::word::parse_brace_expansions(word, &ParserOptions::default()) {
        Ok(pieces) => pieces
            .iter()
            .flatten()
            .any(|piece| matches!(piece, BraceExpressionOrText::Expr(_))),
        Err(_error) => true,
    }
}

fn unquoted_one_word(piece: &WordPiece) -> bool {
    match piece {
        WordPiece::Text(text) => !text.contains(PATTERN_CHARACTERS),
        WordPiece::DoubleQuotedSequence(inner) | WordPiece::GettextDoubleQuotedSequence(inner) => {
            quoted_one_word(inner)
        }
        WordPiece::SingleQuotedText(_)
        | WordPiece::AnsiCQuotedText(_)
        | WordPiece::EscapeSequence(_)
        | WordPiece::TildeExpansion(_) => true,
        WordPiece::ParameterExpansion(_)
        | WordPiece::CommandSubstitution(_)
        | WordPiece::BackquotedCommandSubstitution(_)
        | WordPiece::ArithmeticExpression(_) => false,
    }
}

/// Returns `true` if the pieces of a word in double quotes give one word.
/// Only a parameter expansion can give more than one word there.
fn quoted_one_word(pieces: &[WordPieceWithSource]) -> bool {
    pieces.iter().all(|piece| match &piece.piece {
        WordPiece::ParameterExpansion(expression) => {
            expansion_one_word(expression)
                && conditional_word(&piece.piece).is_none_or(value_one_word)
        }
        WordPiece::DoubleQuotedSequence(inner) | WordPiece::GettextDoubleQuotedSequence(inner) => {
            quoted_one_word(inner)
        }
        WordPiece::Text(_)
        | WordPiece::SingleQuotedText(_)
        | WordPiece::AnsiCQuotedText(_)
        | WordPiece::EscapeSequence(_)
        | WordPiece::TildeExpansion(_)
        | WordPiece::CommandSubstitution(_)
        | WordPiece::BackquotedCommandSubstitution(_)
        | WordPiece::ArithmeticExpression(_) => true,
    })
}

/// Returns `true` if a parameter expansion in double quotes gives one
/// word. `"$@"`, `"${list[@]}"`, and a list of names or keys can give
/// zero words or more than one word.
fn expansion_one_word(expression: &ParameterExpr) -> bool {
    if matches!(expression, ParameterExpr::ParameterLength { .. }) {
        return true;
    }
    if let ParameterExpr::VariableNames { concatenate, .. }
    | ParameterExpr::MemberKeys { concatenate, .. } = expression
    {
        return *concatenate;
    }
    let separate_words = matches!(
        expression,
        ParameterExpr::Transform {
            op: ParameterTransformOp::PossiblyQuoteWithArraysExpanded {
                separate_words: true
            },
            ..
        }
    );
    !separate_words && parameter_one_word(expression)
}

/// Returns `true` if the value of a form such as `${name:-value}` gives
/// one word. The double quotes around the expansion also hold the value.
fn value_one_word(value: &str) -> bool {
    indirect(value).is_empty()
        && brush_parser::word::parse(value, &ParserOptions::default())
            .is_ok_and(|pieces| quoted_one_word(&pieces))
}

fn parameter_one_word(expression: &ParameterExpr) -> bool {
    parameter_of(expression).is_some_and(|parameter| {
        !matches!(
            parameter,
            Parameter::NamedWithAllIndices {
                concatenate: false,
                ..
            } | Parameter::Special(SpecialParameter::AllPositionalParameters {
                concatenate: false
            })
        )
    })
}

/// Returns the parameter of an expansion. A list of names or of keys has
/// no parameter.
const fn parameter_of(expression: &ParameterExpr) -> Option<&Parameter> {
    match expression {
        ParameterExpr::Parameter { parameter, .. }
        | ParameterExpr::UseDefaultValues { parameter, .. }
        | ParameterExpr::AssignDefaultValues { parameter, .. }
        | ParameterExpr::IndicateErrorIfNullOrUnset { parameter, .. }
        | ParameterExpr::UseAlternativeValue { parameter, .. }
        | ParameterExpr::ParameterLength { parameter, .. }
        | ParameterExpr::RemoveSmallestSuffixPattern { parameter, .. }
        | ParameterExpr::RemoveLargestSuffixPattern { parameter, .. }
        | ParameterExpr::RemoveSmallestPrefixPattern { parameter, .. }
        | ParameterExpr::RemoveLargestPrefixPattern { parameter, .. }
        | ParameterExpr::Substring { parameter, .. }
        | ParameterExpr::Transform { parameter, .. }
        | ParameterExpr::UppercaseFirstChar { parameter, .. }
        | ParameterExpr::UppercasePattern { parameter, .. }
        | ParameterExpr::LowercaseFirstChar { parameter, .. }
        | ParameterExpr::LowercasePattern { parameter, .. }
        | ParameterExpr::ReplaceSubstring { parameter, .. } => Some(parameter),
        ParameterExpr::VariableNames { .. } | ParameterExpr::MemberKeys { .. } => None,
    }
}
