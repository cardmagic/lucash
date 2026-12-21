//! Typed SMT terms. Only generated identifiers and validated literals reach the solver.

use lucash_syntax::{
    expression::{self, Expression, Operator},
    types::{self, Literal, Type},
};
use std::collections::BTreeMap;

pub type Checked<T> = Result<T, &'static str>;
pub type Names = BTreeMap<String, Term>;

#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Sort {
    Real,
    Bool,
    Text,
    Null,
}

impl Sort {
    pub const fn name(self) -> &'static str {
        match self {
            Self::Real => "Real",
            Self::Bool | Self::Null => "Bool",
            Self::Text => "String",
        }
    }
}

#[derive(Clone)]
pub struct Term {
    pub sort: Sort,
    pub text: String,
    pub literal: Option<String>,
}

impl Term {
    pub fn new(sort: Sort, text: impl Into<String>) -> Self {
        Self {
            sort,
            text: text.into(),
            literal: None,
        }
    }

    pub fn require(self, sort: Sort) -> Checked<String> {
        if self.sort != sort {
            return Err("unsupported operand type");
        }
        Ok(self.text)
    }
}

fn decimal_parts(value: &str) -> (&str, &str) {
    let magnitude = value.strip_prefix(['+', '-']).unwrap_or(value);
    let (whole, fraction) = magnitude.split_once('.').unwrap_or((magnitude, ""));
    let digits = whole.trim_start_matches('0');
    let integer = if digits.is_empty() { "0" } else { digits };
    let significant = fraction.trim_end_matches('0');
    (
        integer,
        if significant.is_empty() {
            "0"
        } else {
            significant
        },
    )
}

fn exact_literal(value: &str) -> bool {
    const MAX_BINARY64_DECIMAL_PLACES: usize = 1074;
    let Ok(parsed) = value.parse::<f64>() else {
        return false;
    };
    let expanded = format!("{:.MAX_BINARY64_DECIMAL_PLACES$}", parsed.abs());
    parsed.is_finite() && decimal_parts(value) == decimal_parts(&expanded)
}

pub fn number(value: &str) -> Checked<Term> {
    if !types::is_number(value) {
        return Err("unsupported number");
    }
    if !exact_literal(value) {
        return Err("numeric literal requires runtime rounding");
    }
    let (integer, fraction) = decimal_parts(value);
    let decimal = format!("{integer}.{fraction}");
    let text = if value.starts_with('-') {
        format!("(- {decimal})")
    } else {
        decimal
    };
    Ok(Term::new(Sort::Real, text))
}

pub fn string(value: &str) -> Checked<Term> {
    if value
        .chars()
        .any(|character| u32::from(character) > 0x2ffff)
    {
        return Err("character outside solver range");
    }
    let mut text = String::from("\"");
    for character in value.chars() {
        use std::fmt::Write as _;
        let _ = write!(text, "\\u{{{:x}}}", u32::from(character));
    }
    text.push('"');
    Ok(Term {
        sort: Sort::Text,
        text,
        literal: Some(value.to_owned()),
    })
}

pub fn domain(type_name: &str) -> Checked<(Sort, Vec<String>)> {
    let kind = types::parse(type_name).map_err(|_| "unsupported parameter type")?;
    match kind {
        Type::Boolean => Ok((Sort::Bool, vec![])),
        Type::Number => Ok((Sort::Real, vec![])),
        Type::String => Ok((Sort::Text, vec![])),
        Type::Null => Ok((Sort::Null, vec![String::from("false")])),
        Type::Any
        | Type::Unknown
        | Type::Block
        | Type::Literal(_)
        | Type::Array(_)
        | Type::Record(..)
        | Type::Object(_)
        | Type::Union(_)
        | Type::Alias(_) => literals(kind.members()),
    }
}

fn literals(members: &[Type]) -> Checked<(Sort, Vec<String>)> {
    let mut sort = None;
    let mut terms = Vec::new();
    for member in members {
        let Type::Literal(literal) = member else {
            return Err("unsupported parameter type");
        };
        let term = match literal {
            Literal::Text(value) => string(value)?,
            Literal::Number(value) => number(value)?,
            Literal::Boolean(value) => Term::new(Sort::Bool, value.to_string()),
        };
        if sort
            .replace(term.sort)
            .is_some_and(|prior| prior != term.sort)
        {
            return Err("mixed literal union");
        }
        terms.push(term.text);
    }
    Ok((sort.ok_or("empty union")?, terms))
}

pub fn parse(text: &str) -> Checked<Expression> {
    expression::parse(text).map_err(|_| "invalid expression")
}

pub fn encode(value: &Expression, names: &Names, assertions: &mut String) -> Checked<Term> {
    let mut child = |inner| encode(inner, names, assertions);
    match value {
        Expression::Boolean(flag) => Ok(Term::new(Sort::Bool, flag.to_string())),
        Expression::Null => Ok(Term::new(Sort::Null, "false")),
        Expression::Number(text) => number(text),
        Expression::Text(text) => string(text),
        Expression::Name(name) => names.get(name).cloned().ok_or("unknown name"),
        Expression::Not(inner) => {
            let operand = child(inner)?.require(Sort::Bool)?;
            Ok(Term::new(Sort::Bool, format!("(not {operand})")))
        }
        Expression::Negate(inner) => {
            let operand = child(inner)?.require(Sort::Real)?;
            Ok(Term::new(Sort::Real, format!("(- {operand})")))
        }
        Expression::Binary {
            operator,
            left,
            right,
        } => binary(*operator, child(left)?, child(right)?),
        Expression::Conditional {
            condition,
            then,
            otherwise,
        } => conditional(child(condition)?, &child(then)?, child(otherwise)?),
        Expression::Template(_)
        | Expression::Array(_)
        | Expression::Record(_)
        | Expression::Member { .. }
        | Expression::Index { .. }
        | Expression::Optional(_)
        | Expression::Call { .. }
        | Expression::FunctionCall { .. }
        | Expression::Arrow { .. }
        | Expression::TypeOf(_) => access(value, names, assertions),
    }
}

fn access(value: &Expression, names: &Names, assertions: &mut String) -> Checked<Term> {
    if let Expression::Member { object, key } = value {
        return crate::verify_strings::length(encode(object, names, assertions)?, key);
    }
    let Expression::Call {
        receiver,
        method,
        arguments,
    } = value
    else {
        return Err("unsupported expression or call");
    };
    let text = encode(receiver, names, assertions)?;
    let terms = arguments
        .iter()
        .map(|argument| encode(argument, names, assertions))
        .collect::<Checked<Vec<_>>>()?;
    crate::verify_strings::method(text, method, &terms, assertions)
}

fn conditional(condition: Term, yes: &Term, otherwise: Term) -> Checked<Term> {
    let test = condition.require(Sort::Bool)?;
    let no = otherwise.require(yes.sort)?;
    Ok(Term::new(
        yes.sort,
        format!("(ite {test} {} {no})", yes.text),
    ))
}

fn binary(operator: Operator, left: Term, right: Term) -> Checked<Term> {
    use Operator::{
        Add, And, Equal, Greater, GreaterOrEqual, Less, LessOrEqual, Multiply, NotEqual, Or,
        Subtract,
    };
    if left.sort != right.sort && matches!(operator, Equal | NotEqual) {
        return Ok(Term::new(Sort::Bool, (operator == NotEqual).to_string()));
    }
    if left.sort == Sort::Text && matches!(operator, Less | LessOrEqual | Greater | GreaterOrEqual)
    {
        return Ok(text_order(operator, left.text, right.require(Sort::Text)?));
    }
    let (symbol, input, output) = match operator {
        And => ("and", Sort::Bool, Sort::Bool),
        Or => ("or", Sort::Bool, Sort::Bool),
        Equal => ("=", left.sort, Sort::Bool),
        NotEqual => ("distinct", left.sort, Sort::Bool),
        Less | LessOrEqual | Greater | GreaterOrEqual => {
            (operator.symbol(), Sort::Real, Sort::Bool)
        }
        Add | Subtract | Multiply => (operator.symbol(), Sort::Real, Sort::Real),
        Operator::Coalesce | Operator::Divide | Operator::Remainder => {
            return Err("unsupported operator");
        }
    };
    let first = left.require(input)?;
    let second = right.require(input)?;
    Ok(Term::new(output, format!("({symbol} {first} {second})")))
}

fn text_order(operator: Operator, left: String, right: String) -> Term {
    let symbol = if matches!(operator, Operator::Less | Operator::Greater) {
        "str.<"
    } else {
        "str.<="
    };
    let (first, second) = if matches!(operator, Operator::Greater | Operator::GreaterOrEqual) {
        (right, left)
    } else {
        (left, right)
    };
    Term::new(Sort::Bool, format!("({symbol} {first} {second})"))
}

#[cfg(test)]
mod tests {
    #[test]
    fn exact_binary64_literals() {
        for value in ["0", "10", "00.50", "0.25", "-0.0", "9007199254740992"] {
            assert!(super::exact_literal(value), "{value}");
        }
        for value in ["0.1", "9007199254740993", "-9007199254740993"] {
            assert!(!super::exact_literal(value), "{value}");
        }
    }

    #[test]
    fn canonical_numbers() {
        assert_eq!(super::number("-000.5").unwrap().text, "(- 0.5)");
        assert_eq!(super::number("000").unwrap().text, "0.0");
        assert_eq!(super::number("+0012").unwrap().text, "12.0");
    }
}
