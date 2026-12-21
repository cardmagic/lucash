//! The expansions in a word.

use std::collections::BTreeSet;

use brush_parser::{
    ParserOptions,
    word::{Parameter, ParameterExpr, SpecialParameter, WordPiece, WordPieceWithSource},
};

/// Returns the text of each expansion in a word that is outside quotes and
/// can split into words. The expansion of a number cannot split.
pub fn splitting(word: &str, numbers: &BTreeSet<&str>) -> Vec<String> {
    pieces(word)
        .iter()
        .filter(|piece| can_split(&piece.piece, numbers))
        .filter_map(|piece| text(word, piece))
        .collect()
}

pub fn has_unquoted_substitution(word: &str) -> bool {
    pieces(word).iter().any(|piece| {
        matches!(
            piece.piece,
            WordPiece::CommandSubstitution(_) | WordPiece::BackquotedCommandSubstitution(_)
        ) || conditional_word(&piece.piece).is_some_and(has_unquoted_substitution)
    })
}

pub fn conditional_words(word: &str) -> Vec<String> {
    all_pieces(&pieces(word))
        .into_iter()
        .filter_map(|piece| conditional_word(&piece.piece).map(str::to_owned))
        .collect()
}

pub fn conditional_word(piece: &WordPiece) -> Option<&str> {
    let WordPiece::ParameterExpansion(expression) = piece else {
        return None;
    };
    let (ParameterExpr::UseDefaultValues { default_value, .. }
    | ParameterExpr::AssignDefaultValues { default_value, .. }
    | ParameterExpr::UseAlternativeValue {
        alternative_value: default_value,
        ..
    }) = expression
    else {
        return None;
    };
    default_value.as_deref()
}

/// Returns `true` if a word has a parameter expansion, a command
/// substitution, or an arithmetic expansion, also inside double quotes.
pub fn has_expansion(word: &str) -> bool {
    all_pieces(&pieces(word))
        .iter()
        .any(|piece| is_expansion(&piece.piece))
}

/// Returns the text of each indirect expansion in a word, such as
/// `${!name}`, also inside double quotes. A list of the keys of an array,
/// `${!name[@]}`, and a list of names, `${!prefix*}`, are not indirect.
pub fn indirect(word: &str) -> Vec<String> {
    all_pieces(&pieces(word))
        .into_iter()
        .filter(|piece| can_be_indirect(&piece.piece))
        .filter_map(|piece| text(word, piece))
        .filter(|text| text.starts_with("${!"))
        .collect()
}

/// Returns the text of each parameter expansion in a word, also inside
/// double quotes, such as `$1`, `${name:-x}`, or `$@`.
pub fn parameters(word: &str) -> Vec<String> {
    all_pieces(&pieces(word))
        .into_iter()
        .filter(|piece| matches!(piece.piece, WordPiece::ParameterExpansion(_)))
        .filter_map(|piece| text(word, piece))
        .collect()
}

/// Returns the text inside each command substitution of a word, `$( … )`
/// or a pair of backquotes, also inside double quotes.
pub fn substitutions(word: &str) -> Vec<String> {
    all_pieces(&pieces(word))
        .into_iter()
        .filter_map(|piece| match &piece.piece {
            WordPiece::CommandSubstitution(text)
            | WordPiece::BackquotedCommandSubstitution(text) => Some(text.clone()),
            WordPiece::Text(_)
            | WordPiece::SingleQuotedText(_)
            | WordPiece::AnsiCQuotedText(_)
            | WordPiece::DoubleQuotedSequence(_)
            | WordPiece::GettextDoubleQuotedSequence(_)
            | WordPiece::TildeExpansion(_)
            | WordPiece::ParameterExpansion(_)
            | WordPiece::EscapeSequence(_)
            | WordPiece::ArithmeticExpression(_) => None,
        })
        .collect()
}

pub fn all_pieces(pieces: &[WordPieceWithSource]) -> Vec<&WordPieceWithSource> {
    pieces
        .iter()
        .flat_map(|piece| {
            let mut found = vec![piece];
            if let WordPiece::DoubleQuotedSequence(inner)
            | WordPiece::GettextDoubleQuotedSequence(inner) = &piece.piece
            {
                found.extend(all_pieces(inner));
            }
            found
        })
        .collect()
}

const fn can_be_indirect(piece: &WordPiece) -> bool {
    let WordPiece::ParameterExpansion(expression) = piece else {
        return false;
    };
    !matches!(
        expression,
        ParameterExpr::MemberKeys { .. } | ParameterExpr::VariableNames { .. }
    )
}

const fn is_expansion(piece: &WordPiece) -> bool {
    matches!(
        piece,
        WordPiece::ParameterExpansion(_)
            | WordPiece::CommandSubstitution(_)
            | WordPiece::BackquotedCommandSubstitution(_)
            | WordPiece::ArithmeticExpression(_)
    )
}

fn pieces(word: &str) -> Vec<WordPieceWithSource> {
    brush_parser::word::parse(word, &ParserOptions::default()).unwrap_or_default()
}

fn text(word: &str, piece: &WordPieceWithSource) -> Option<String> {
    word.get(piece.start_index..piece.end_index)
        .map(str::to_owned)
}

fn can_split(piece: &WordPiece, numbers: &BTreeSet<&str>) -> bool {
    match piece {
        WordPiece::ParameterExpansion(expression) => !is_number(expression, numbers),
        WordPiece::CommandSubstitution(_) | WordPiece::BackquotedCommandSubstitution(_) => true,
        WordPiece::Text(_)
        | WordPiece::SingleQuotedText(_)
        | WordPiece::AnsiCQuotedText(_)
        | WordPiece::DoubleQuotedSequence(_)
        | WordPiece::GettextDoubleQuotedSequence(_)
        | WordPiece::TildeExpansion(_)
        | WordPiece::EscapeSequence(_)
        | WordPiece::ArithmeticExpression(_) => false,
    }
}

fn is_number(expression: &ParameterExpr, numbers: &BTreeSet<&str>) -> bool {
    if matches!(expression, ParameterExpr::ParameterLength { .. }) {
        return true;
    }
    let ParameterExpr::Parameter {
        parameter,
        indirect: false,
    } = expression
    else {
        return false;
    };
    match parameter {
        Parameter::Named(name) => numbers.contains(name.as_str()),
        Parameter::Special(special) => matches!(
            special,
            SpecialParameter::PositionalParameterCount
                | SpecialParameter::LastExitStatus
                | SpecialParameter::ProcessId
                | SpecialParameter::LastBackgroundProcessId
        ),
        Parameter::Positional(_)
        | Parameter::NamedWithIndex { .. }
        | Parameter::NamedWithAllIndices { .. } => false,
    }
}
