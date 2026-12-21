//! The types that lsc infers for bash words (section 2.3 of the spec), and
//! the rule for which inferred types can convert to a declared type.

use brush_parser::{
    ParserOptions,
    word::{Parameter, ParameterExpr, SpecialParameter, WordPiece},
};
use lucash_syntax::types::{Literal, Type, is_integer, is_number};

use crate::{aliases::Aliases, literals::mismatch, name_types::NameTypes};

/// What lsc knows about the types of a script.
pub struct TypeContext {
    /// The type aliases of the script.
    pub aliases: Aliases,
    /// The name and the resolved return type of each typed function.
    pub return_types: Vec<(String, Option<Type>)>,
    /// The type of each name whose declarations agree.
    pub names: NameTypes,
}

impl TypeContext {
    /// Returns the type of a word with one expansion, or `None` if lsc
    /// cannot tell. Literal text, and text around an expansion, are not
    /// part of this rule.
    pub fn word_type(&self, word: &str) -> Option<Type> {
        let pieces = brush_parser::word::parse(word, &ParserOptions::default()).ok()?;
        let [piece] = pieces.as_slice() else {
            return None;
        };
        let piece = if let WordPiece::DoubleQuotedSequence(inner) = &piece.piece {
            let [only] = inner.as_slice() else {
                return None;
            };
            &only.piece
        } else {
            &piece.piece
        };
        match piece {
            WordPiece::ArithmeticExpression(_) => Some(Type::Number),
            WordPiece::CommandSubstitution(command)
            | WordPiece::BackquotedCommandSubstitution(command) => Some(self.output_type(command)),
            WordPiece::ParameterExpansion(expression) => self.expansion_type(expression),
            WordPiece::Text(_)
            | WordPiece::SingleQuotedText(_)
            | WordPiece::AnsiCQuotedText(_)
            | WordPiece::DoubleQuotedSequence(_)
            | WordPiece::GettextDoubleQuotedSequence(_)
            | WordPiece::TildeExpansion(_)
            | WordPiece::EscapeSequence(_) => None,
        }
    }

    /// Returns the type of the output of a command: the return type of a
    /// typed function, else `string`.
    pub fn output_type(&self, command: &str) -> Type {
        let function = command.split_whitespace().next().unwrap_or_default();
        self.return_types
            .iter()
            .find(|(name, _type)| name == function)
            .and_then(|(_name, returns)| returns.clone())
            .filter(|returns| *returns != Type::Boolean)
            .unwrap_or(Type::String)
    }

    fn expansion_type(&self, expression: &ParameterExpr) -> Option<Type> {
        if matches!(expression, ParameterExpr::ParameterLength { .. }) {
            return Some(Type::Number);
        }
        let ParameterExpr::Parameter {
            parameter,
            indirect: false,
        } = expression
        else {
            return None;
        };
        self.parameter_type(parameter)
    }

    fn parameter_type(&self, parameter: &Parameter) -> Option<Type> {
        match parameter {
            Parameter::Named(name) => self.names.get(name).map(scalar_of),
            Parameter::NamedWithIndex { name, .. } => element_of(self.names.get(name)?),
            Parameter::Special(special) => matches!(
                special,
                SpecialParameter::PositionalParameterCount
                    | SpecialParameter::LastExitStatus
                    | SpecialParameter::ProcessId
                    | SpecialParameter::LastBackgroundProcessId
            )
            .then_some(Type::Number),
            Parameter::Positional(_) | Parameter::NamedWithAllIndices { .. } => None,
        }
    }
}

/// Returns the type of `$name`: the first element of an array, as in bash.
/// The other types keep their type.
fn scalar_of(declared: &Type) -> Type {
    element_of(declared)
        .filter(|_element| matches!(declared, Type::Array(_)))
        .unwrap_or_else(|| declared.clone())
}

/// Returns the type of an element of an array, or of a value of a record.
pub fn element_of(declared: &Type) -> Option<Type> {
    if let Type::Array(element) | Type::Record(_, element) = declared {
        return Some((**element).clone());
    }
    None
}

/// Returns `true` if the text of each value of `source` can convert to
/// `target`. Text can convert at runtime, so a string is never an error.
pub fn may_convert(source: &Type, target: &Type) -> bool {
    source
        .members()
        .iter()
        .all(|member| member_converts(member, target))
}

fn member_converts(member: &Type, target: &Type) -> bool {
    match member {
        Type::Literal(literal) => mismatch(target, &literal_text(literal)).is_none(),
        Type::Number => target.members().iter().any(takes_a_number),
        Type::Integer => target.members().iter().any(takes_an_integer),
        Type::Boolean => ["true", "false"]
            .iter()
            .any(|text| mismatch(target, text).is_none()),
        Type::Null => mismatch(target, "").is_none(),
        Type::Union(_) => may_convert(member, target),
        Type::String
        | Type::Any
        | Type::Unknown
        | Type::Block
        | Type::Alias(_)
        | Type::Array(_)
        | Type::Record(..)
        | Type::Object(_) => true,
    }
}

fn takes_a_number(target: &Type) -> bool {
    match target {
        Type::String
        | Type::Any
        | Type::Unknown
        | Type::Block
        | Type::Number
        | Type::Literal(Literal::Number(_)) => true,
        Type::Literal(Literal::Text(text)) => is_number(text.trim()),
        Type::Boolean
        | Type::Integer
        | Type::Null
        | Type::Literal(Literal::Boolean(_))
        | Type::Array(_)
        | Type::Record(..)
        | Type::Object(_)
        | Type::Union(_)
        | Type::Alias(_) => false,
    }
}

fn takes_an_integer(target: &Type) -> bool {
    match target {
        Type::Integer => true,
        Type::Literal(Literal::Number(value) | Literal::Text(value)) => is_integer(value.trim()),
        Type::String
        | Type::Number
        | Type::Boolean
        | Type::Null
        | Type::Any
        | Type::Unknown
        | Type::Block
        | Type::Literal(Literal::Boolean(_))
        | Type::Array(_)
        | Type::Record(..)
        | Type::Object(_)
        | Type::Union(_)
        | Type::Alias(_) => takes_a_number(target),
    }
}

/// Returns the text of a literal value, as bash prints it.
pub fn literal_text(literal: &Literal) -> String {
    match literal {
        Literal::Text(text) | Literal::Number(text) => text.clone(),
        Literal::Boolean(flag) => flag.to_string(),
    }
}
