//! Checks each `requires` clause at a call whose arguments are all literal
//! text. lsc folds the clause with the values of the arguments, with the
//! same operator rules as the runtime.

use brush_parser::ast::SimpleCommand;
use lucash_syntax::{
    arithmetic::{Arithmetic, arithmetic, negate},
    contract::{Clause, ClauseKind, Contract, ContractParameter},
    expression::{self, Expression, TemplatePart},
    operators::{Operator, Scalar, compare},
    types::is_number,
};

use crate::Diagnostic;

/// A value that lsc knows before the script runs.
#[derive(Clone)]
enum Literal {
    Text(String),
    Number(String),
    Boolean(bool),
}

impl Literal {
    fn scalar(&self) -> Scalar<'_> {
        match self {
            Self::Text(text) => Scalar::Text(text),
            Self::Number(number) => Scalar::Number(number),
            Self::Boolean(flag) => Scalar::Boolean(*flag),
        }
    }

    fn text(&self) -> String {
        match self {
            Self::Text(text) | Self::Number(text) => text.clone(),
            Self::Boolean(flag) => flag.to_string(),
        }
    }

    const fn flag(&self) -> Option<bool> {
        match self {
            Self::Boolean(flag) => Some(*flag),
            Self::Text(_) | Self::Number(_) => None,
        }
    }
}

/// Returns an error for each call with literal arguments that breaks a
/// `requires` clause of a function in the same file.
pub fn check(file: &str, contracts: &[Contract], command: &SimpleCommand) -> Vec<Diagnostic> {
    let Some(name) = &command.word_or_name else {
        return Vec::new();
    };
    let Some(contract) = contracts
        .iter()
        .find(|contract| contract.name == name.value)
    else {
        return Vec::new();
    };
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
                "call of `{}` breaks `requires {}` (line {})",
                contract.name, clause.expression, clause.line
            );
            Diagnostic::at(file, start.line, start.column, message)
        })
        .collect()
}

/// Returns the value of each parameter at the call, or `None` if an
/// argument is not literal text or does not fit a `number` parameter.
fn argument_values(contract: &Contract, command: &SimpleCommand) -> Option<Vec<(String, Literal)>> {
    let words: Vec<&str> = crate::arguments(command)
        .map(|word| word.value.as_str())
        .collect();
    if words.iter().any(|word| word.contains(['$', '`'])) {
        return None;
    }
    contract
        .parameters
        .iter()
        .zip(0..)
        .filter(|(parameter, _index)| !parameter.rest)
        .map(|(parameter, index)| {
            let text = words.get(index).copied().or(parameter.default.as_deref());
            let text = brush_parser::unquote_str(text.unwrap_or_default());
            Some((parameter.name.clone(), literal(parameter, text)?))
        })
        .collect()
}

fn literal(parameter: &ContractParameter, text: String) -> Option<Literal> {
    match parameter.type_name.as_str() {
        "number" => is_number(&text).then_some(Literal::Number(text)),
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
        Expression::Name(name) => values
            .iter()
            .find(|(known, _value)| known == name)
            .map(|(_name, value)| value.clone()),
        Expression::Not(operand) => fold(operand, values)?
            .flag()
            .map(|flag| Literal::Boolean(!flag)),
        Expression::Negate(operand) => match fold(operand, values)? {
            Literal::Number(number) => negate(&number).ok().map(Literal::Number),
            Literal::Text(_) | Literal::Boolean(_) => None,
        },
        Expression::Binary {
            operator,
            left,
            right,
        } => fold_binary(*operator, (left, right), values),
        Expression::Template(parts) => fold_template(parts, values),
        Expression::Call {
            receiver,
            method,
            arguments,
        } => fold_call(fold(receiver, values)?, method, arguments, values),
        Expression::Null
        | Expression::Array(_)
        | Expression::Record(_)
        | Expression::Arrow { .. } => None,
    }
}

/// Folds a string with names in it. Each name must have a known value.
fn fold_template(parts: &[TemplatePart], values: &[(String, Literal)]) -> Option<Literal> {
    parts
        .iter()
        .map(|part| match part {
            TemplatePart::Text(text) => Some(text.clone()),
            TemplatePart::Name(name) => values
                .iter()
                .find(|(known, _value)| known == name)
                .map(|(_name, value)| value.text()),
            TemplatePart::Command(_) => None,
        })
        .collect::<Option<String>>()
        .map(Literal::Text)
}

/// Folds a method call with the rules of the runtime. Only `startsWith`
/// takes a literal string; lsc skips each other method.
fn fold_call(
    receiver: Literal,
    method: &str,
    arguments: &[Expression],
    values: &[(String, Literal)],
) -> Option<Literal> {
    let [argument] = arguments else {
        return None;
    };
    match (method, receiver, fold(argument, values)?) {
        ("startsWith", Literal::Text(text), Literal::Text(prefix)) => {
            Some(Literal::Boolean(text.starts_with(&prefix)))
        }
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
    let decides = operator == Operator::Or;
    if fold(left, values)?.flag()? == decides {
        return Some(Literal::Boolean(decides));
    }
    fold(right, values)?.flag().map(Literal::Boolean)
}
