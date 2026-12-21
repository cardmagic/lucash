//! Checks each `requires` clause at a call whose arguments are all literal
//! text. lsc folds the clause with the values of the arguments, with the
//! same operator rules as the runtime.

use brush_parser::ast::SimpleCommand;
use lucash_syntax::{
    arithmetic::{Arithmetic, arithmetic, negate},
    contract::{Clause, ClauseKind, Contract, ContractParameter},
    expression::{self, Expression, TemplatePart},
    operators::{Operator, Scalar, compare},
    types::{is_integer, is_number},
};

use crate::{Diagnostic, located_contract::LocatedContract};

/// A value that lsc knows before the script runs.
#[derive(Clone)]
enum Literal {
    Text(String),
    Number(String),
    Boolean(bool),
    Null,
}

impl Literal {
    fn scalar(&self) -> Scalar<'_> {
        match self {
            Self::Text(text) => Scalar::Text(text),
            Self::Number(number) => Scalar::Number(number),
            Self::Boolean(flag) => Scalar::Boolean(*flag),
            Self::Null => Scalar::Null,
        }
    }

    fn text(&self) -> String {
        match self {
            Self::Text(text) | Self::Number(text) => text.clone(),
            Self::Boolean(flag) => flag.to_string(),
            Self::Null => String::new(),
        }
    }

    /// Returns the value of `typeof`, with the kind names of the runtime.
    fn type_of(&self) -> Self {
        let kind = match self {
            Self::Text(_) => "string",
            Self::Number(_) => "number",
            Self::Boolean(_) => "boolean",
            Self::Null => "null",
        };
        Self::Text(String::from(kind))
    }

    const fn flag(&self) -> Option<bool> {
        match self {
            Self::Boolean(flag) => Some(*flag),
            Self::Text(_) | Self::Number(_) | Self::Null => None,
        }
    }
}

/// Returns an error for each call with literal arguments that breaks a
/// `requires` clause of one of the contracts.
pub fn check(
    file: &str,
    contracts: &[LocatedContract],
    command: &SimpleCommand,
) -> Vec<Diagnostic> {
    let Some(name) = &command.word_or_name else {
        return Vec::new();
    };
    let called = name.value.trim_end_matches('\r');
    let Some(located) = contracts
        .iter()
        .find(|located| located.contract.name == called)
    else {
        return Vec::new();
    };
    let contract = &located.contract;
    let Some(values) = argument_values(contract, command) else {
        return Vec::new();
    };
    let Some(start) = name.loc.as_ref().map(|location| &location.start) else {
        return Vec::new();
    };
    contract
        .clauses
        .iter()
        .filter(|clause| clause.kind == ClauseKind::Requires && breaks(clause, &values))
        .map(|clause| {
            let message = format!(
                "call of `{}` breaks `requires {}` ({})",
                contract.name,
                clause.expression,
                located.location(clause)
            );
            Diagnostic::at(file, start.line, start.column, message)
        })
        .collect()
}

/// Returns the value of each parameter at the call, or `None` if an
/// argument is not literal text or does not fit a `number` parameter.
fn argument_values(contract: &Contract, command: &SimpleCommand) -> Option<Vec<(String, Literal)>> {
    let words: Vec<&str> = crate::words::call_arguments(command)
        .map(|argument| argument.map(|word| word.value.trim_end_matches('\r')))
        .collect::<Option<_>>()?;
    if words.iter().any(|word| word.contains(['$', '`'])) {
        return None;
    }
    contract
        .parameters
        .iter()
        .zip(0..)
        .filter(|(parameter, _index)| !parameter.rest)
        .map(|(parameter, index)| {
            let given = words
                .get(index)
                .map(|word| brush_parser::unquote_str(word))
                .filter(|text| !text.is_empty());
            let text =
                given.or_else(|| parameter.default.as_deref().map(brush_parser::unquote_str));
            let text = text.unwrap_or_default();
            Some((parameter.name.clone(), literal(parameter, text)?))
        })
        .collect()
}

fn literal(parameter: &ContractParameter, text: String) -> Option<Literal> {
    match parameter.type_name.as_str() {
        "number" => is_number(text.trim()).then(|| Literal::Number(text.trim().to_owned())),
        "integer" => is_integer(text.trim()).then(|| Literal::Number(text.trim().to_owned())),
        "boolean" if text == "true" || text == "false" => Some(Literal::Boolean(text == "true")),
        _ => Some(Literal::Text(text)),
    }
}

/// Returns `true` only if lsc can fold the clause and its value is false.
fn breaks(clause: &Clause, values: &[(String, Literal)]) -> bool {
    expression::parse(&clause.expression)
        .ok()
        .and_then(|parsed| fold(&parsed, values))
        .and_then(|value| value.flag())
        == Some(false)
}

fn fold(expression: &Expression, values: &[(String, Literal)]) -> Option<Literal> {
    match expression {
        Expression::Text(text) => Some(Literal::Text(text.clone())),
        Expression::Number(number) => Some(Literal::Number(number.clone())),
        Expression::Boolean(flag) => Some(Literal::Boolean(*flag)),
        Expression::Null => Some(Literal::Null),
        Expression::Name(name) => value_of(name, values),
        Expression::Not(operand) => fold(operand, values)?
            .flag()
            .map(|flag| Literal::Boolean(!flag)),
        Expression::Negate(operand) => fold_negate(operand, values),
        Expression::TypeOf(operand) => Some(fold(operand, values)?.type_of()),
        Expression::Binary {
            operator,
            left,
            right,
        } => fold_binary(*operator, (left, right), values),
        Expression::Conditional {
            condition,
            then,
            otherwise,
        } => fold_conditional([condition, then, otherwise], values),
        Expression::Template(parts) => fold_template(parts, values),
        Expression::Call {
            receiver,
            method,
            arguments,
        } => fold_call(fold(receiver, values)?, method, arguments, values),
        Expression::Member { object, key } => fold_member(fold(object, values)?, key),
        Expression::Array(_)
        | Expression::Record(_)
        | Expression::Arrow { .. }
        | Expression::Index { .. }
        | Expression::Optional(_)
        | Expression::FunctionCall { .. } => None,
    }
}

fn value_of(name: &str, values: &[(String, Literal)]) -> Option<Literal> {
    values
        .iter()
        .find(|(known, _value)| known == name)
        .map(|(_name, value)| value.clone())
}

/// Folds `.length` of a string. lsc skips each other member.
fn fold_member(object: Literal, key: &str) -> Option<Literal> {
    match (object, key) {
        (Literal::Text(text), "length") => Some(Literal::Number(text.chars().count().to_string())),
        (Literal::Text(_) | Literal::Number(_) | Literal::Boolean(_) | Literal::Null, _) => None,
    }
}

fn fold_negate(operand: &Expression, values: &[(String, Literal)]) -> Option<Literal> {
    match fold(operand, values)? {
        Literal::Number(number) => negate(&number).ok().map(Literal::Number),
        Literal::Text(_) | Literal::Boolean(_) | Literal::Null => None,
    }
}

fn fold_conditional(
    [condition, then, otherwise]: [&Expression; 3],
    values: &[(String, Literal)],
) -> Option<Literal> {
    let chosen = if fold(condition, values)?.flag()? {
        then
    } else {
        otherwise
    };
    fold(chosen, values)
}

/// Folds a string with names in it. Each name must have a known value.
fn fold_template(parts: &[TemplatePart], values: &[(String, Literal)]) -> Option<Literal> {
    parts
        .iter()
        .map(|part| match part {
            TemplatePart::Text(text) => Some(text.clone()),
            TemplatePart::Name(name) => value_of(name, values).map(|value| value.text()),
            TemplatePart::Expression(expression) => {
                fold(expression, values).map(|value| value.text())
            }
            TemplatePart::Command(_) => None,
        })
        .collect::<Option<String>>()
        .map(Literal::Text)
}

/// Folds a method call of a string with the rules of the runtime. lsc
/// skips each other method.
fn fold_call(
    receiver: Literal,
    method: &str,
    arguments: &[Expression],
    values: &[(String, Literal)],
) -> Option<Literal> {
    let Literal::Text(text) = receiver else {
        return None;
    };
    let argument = match arguments {
        [] => None,
        [argument] => Some(fold(argument, values)?),
        _ => return None,
    };
    match (method, argument) {
        ("trim", None) => Some(Literal::Text(text.trim().to_owned())),
        ("toUpperCase", None) => Some(Literal::Text(text.to_uppercase())),
        ("toLowerCase", None) => Some(Literal::Text(text.to_lowercase())),
        ("startsWith", Some(Literal::Text(prefix))) => {
            Some(Literal::Boolean(text.starts_with(&prefix)))
        }
        ("endsWith", Some(Literal::Text(suffix))) => {
            Some(Literal::Boolean(text.ends_with(&suffix)))
        }
        ("includes", Some(Literal::Text(part))) => Some(Literal::Boolean(text.contains(&part))),
        _ => None,
    }
}

fn fold_binary(
    operator: Operator,
    (left, right): (&Expression, &Expression),
    values: &[(String, Literal)],
) -> Option<Literal> {
    if operator.is_comparison() {
        let left = fold(left, values)?;
        let right = fold(right, values)?;
        return compare(operator, left.scalar(), right.scalar())
            .ok()
            .map(Literal::Boolean);
    }
    if operator.is_arithmetic() {
        let left = fold(left, values)?;
        let right = fold(right, values)?;
        return match arithmetic(operator, left.scalar(), right.scalar()).ok()? {
            Arithmetic::Number(number) => Some(Literal::Number(number)),
            Arithmetic::Text(text) => Some(Literal::Text(text)),
        };
    }
    if operator == Operator::Coalesce {
        let known = fold(left, values)?;
        if matches!(known, Literal::Null) {
            return fold(right, values);
        }
        return Some(known);
    }
    let decides = operator == Operator::Or;
    if fold(left, values)?.flag()? == decides {
        return Some(Literal::Boolean(decides));
    }
    fold(right, values)?.flag().map(Literal::Boolean)
}
