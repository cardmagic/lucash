//! Typed SMT terms. Only generated identifiers and validated literals reach the solver.

use lucash_syntax::expression::{self, Expression, Operator};
use std::collections::BTreeMap;

pub use crate::verify_numbers::number;
use crate::verify_numbers::{divide, negate, remainder};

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
    pub integer: bool,
}

impl Term {
    pub fn new(sort: Sort, text: impl Into<String>) -> Self {
        Self {
            sort,
            text: text.into(),
            literal: None,
            integer: false,
        }
    }

    pub fn require(self, sort: Sort) -> Checked<String> {
        if self.sort != sort {
            return Err("unsupported operand type");
        }
        Ok(self.text)
    }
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
        integer: false,
    })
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
        Expression::Negate(inner) => negate(child(inner)?),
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
    let integer = yes.integer && otherwise.integer;
    let no = otherwise.require(yes.sort)?;
    Ok(Term {
        integer,
        ..Term::new(yes.sort, format!("(ite {test} {} {no})", yes.text))
    })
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
        Operator::Remainder => return remainder(left, right),
        Operator::Divide => return divide(&left, &right),
        Operator::Coalesce => {
            return Err("unsupported operator");
        }
    };
    let integer = output == Sort::Real && left.integer && right.integer;
    let first = left.require(input)?;
    let second = right.require(input)?;
    Ok(Term {
        integer,
        ..Term::new(output, format!("({symbol} {first} {second})"))
    })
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
