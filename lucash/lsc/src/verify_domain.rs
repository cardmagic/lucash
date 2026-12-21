//! Type domains in the solver: exact real arithmetic, with integer refinements.

use crate::verify_encode::{Checked, Sort, Term, number, string};
use lucash_syntax::types::{self, Literal, Type};

pub struct Domain {
    pub sort: Sort,
    pub integer: bool,
    choices: Vec<String>,
}

impl Domain {
    const fn plain(sort: Sort) -> Self {
        Self::literals(sort, Vec::new())
    }

    const fn literals(sort: Sort, choices: Vec<String>) -> Self {
        Self {
            sort,
            choices,
            integer: false,
        }
    }

    pub const fn error(&self) -> &'static str {
        if self.integer && self.choices.is_empty() {
            "argument not proven to belong to integer domain"
        } else {
            "argument not proven to belong to literal domain"
        }
    }

    pub fn constraint(&self, term: &str) -> Option<String> {
        if self.integer && self.choices.is_empty() {
            return Some(format!(
                "(and (is_int {term}) (<= (- {}.0) {term}) (<= {term} {}.0))",
                i128::MIN.unsigned_abs(),
                i128::MAX
            ));
        }
        if self.choices.is_empty() || self.choices.iter().any(|choice| choice == term) {
            return None;
        }
        let alternatives = self
            .choices
            .iter()
            .map(|choice| format!("(= {term} {choice})"))
            .collect::<Vec<_>>();
        Some(format!("(or {})", alternatives.join(" ")))
    }
}

pub fn domain(type_name: &str) -> Checked<Domain> {
    let kind = types::parse(type_name).map_err(|_| "unsupported parameter type")?;
    match kind {
        Type::Boolean => Ok(Domain::plain(Sort::Bool)),
        Type::Number => Ok(Domain::plain(Sort::Real)),
        Type::Integer => Ok(Domain {
            integer: true,
            ..Domain::plain(Sort::Real)
        }),
        Type::String => Ok(Domain::plain(Sort::Text)),
        Type::Null => Ok(Domain::literals(Sort::Null, vec![String::from("false")])),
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

fn literals(members: &[Type]) -> Checked<Domain> {
    let mut sort = None;
    let mut terms = Vec::new();
    let mut integer = true;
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
        integer &= term.integer;
        terms.push(term.text);
    }
    Ok(Domain {
        integer,
        ..Domain::literals(sort.ok_or("empty union")?, terms)
    })
}
