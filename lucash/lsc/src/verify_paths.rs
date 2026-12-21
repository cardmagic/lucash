//! Symbolic execution with fresh local bindings and a bounded set of paths.

use crate::{
    verify_domain::domain,
    verify_encode::{Checked, Names, Sort, Term, encode, number, parse, string},
    verify_subset::Statement,
};
use lucash_syntax::{
    contract::{ClauseKind, Contract},
    expression::{Expression, Operator},
};
use std::{collections::BTreeSet, fmt::Write as _};

#[derive(Clone, Default)]
pub struct Path {
    pub assertions: String,
    pub names: Names,
    mutable: BTreeSet<String>,
    integer_locals: BTreeSet<String>,
    version: usize,
    returned: Option<u8>,
    pub call: Option<crate::verify_calls::Call>,
    pub missed: BTreeSet<(usize, usize)>,
    pub skipped: Option<&'static str>,
}

impl Path {
    fn enter(contract: &Contract) -> Checked<Self> {
        let mut path = Self::default();
        for (index, parameter) in contract.parameters.iter().enumerate() {
            if parameter.rest || parameter.default.is_some() {
                return Err("rest or default parameter");
            }
            let domain = domain(&parameter.type_name)?;
            let sort = domain.sort;
            let symbol = format!("p{index}");
            let _ = writeln!(path.assertions, "(declare-const {symbol} {})", sort.name());
            if let Some(constraint) = domain.constraint(&symbol) {
                path.assume(&constraint);
            }
            path.names.insert(
                parameter.name.clone(),
                Term {
                    integer: domain.integer,
                    ..Term::new(sort, symbol)
                },
            );
        }
        for clause in &contract.clauses {
            if clause.kind == ClauseKind::Requires {
                path.require(&parse(&clause.expression)?)?;
            }
        }
        Ok(path)
    }

    fn require(&mut self, expression: &Expression) -> Checked<()> {
        let predicate =
            encode(expression, &self.names, &mut self.assertions)?.require(Sort::Bool)?;
        self.assume(&predicate);
        let Expression::Binary {
            operator: Operator::Equal,
            left,
            right,
        } = expression
        else {
            return Ok(());
        };
        if let (Expression::Name(name), Expression::Text(value))
        | (Expression::Text(value), Expression::Name(name)) = (&**left, &**right)
            && let Some(term) = self.names.get_mut(name)
            && term.sort == Sort::Text
        {
            term.literal = Some(value.clone());
        }
        Ok(())
    }

    fn assume(&mut self, predicate: &str) {
        let _ = writeln!(self.assertions, "(assert {predicate})");
    }

    fn bind(&mut self, name: &str, term: &Term) {
        self.version += 1;
        let symbol = format!("v{}", self.version);
        let _ = writeln!(
            self.assertions,
            "(declare-const {symbol} {})",
            term.sort.name()
        );
        self.assume(&format!("(= {symbol} {})", term.text));
        self.names.insert(
            name.to_owned(),
            Term {
                integer: term.integer,
                ..Term::new(term.sort, symbol)
            },
        );
    }

    fn advance(mut self, statement: &Statement) -> Checked<Vec<Self>> {
        if self.returned.is_some() {
            return Ok(vec![self]);
        }
        if self.call.is_some() || self.skipped.is_some() {
            self.record_missed(statement);
            return Ok(vec![self]);
        }
        self.step(statement)
    }

    fn record_missed(&mut self, statement: &Statement) {
        match statement {
            Statement::Call(call) => {
                self.missed.insert((call.line, call.column));
            }
            Statement::Branch(_, yes, no) => {
                for child in yes.iter().chain(no) {
                    self.record_missed(child);
                }
            }
            Statement::Declare { .. }
            | Statement::Assign(..)
            | Statement::Return(_)
            | Statement::Unsupported(_) => {}
        }
    }

    fn step(mut self, statement: &Statement) -> Checked<Vec<Self>> {
        match statement {
            Statement::Unsupported(reason) => self.skipped = Some(reason),
            Statement::Call(call) => self.call = Some(call.clone()),
            Statement::Return(status) => self.returned = Some(*status),
            Statement::Declare {
                name,
                kind,
                annotation,
                value,
            } => {
                self.declare((name, kind, annotation), value)?;
            }
            Statement::Assign(name, word) => {
                self.assign(name, word)?;
            }
            Statement::Branch(test, yes, no) => {
                let predicate =
                    encode(test, &self.names, &mut self.assertions)?.require(Sort::Bool)?;
                let mut positive = self.clone();
                positive.assume(&predicate);
                self.assume(&format!("(not {predicate})"));
                let mut paths = walk(vec![positive], yes)?;
                paths.extend(walk(vec![self], no)?);
                return Ok(paths);
            }
        }
        Ok(vec![self])
    }

    fn declare(
        &mut self,
        (name, kind, annotation): (&str, &str, &str),
        value: &Expression,
    ) -> Checked<()> {
        let term = encode(value, &self.names, &mut self.assertions)?;
        if self.names.contains_key(name) || !compatible(annotation, &term) {
            return Err("shadowing or conversion");
        }
        if kind == "var" {
            self.mutable.insert(name.to_owned());
            if annotation == "integer" {
                self.integer_locals.insert(name.to_owned());
            }
        }
        self.bind(name, &term);
        Ok(())
    }

    fn assign(&mut self, name: &str, word: &str) -> Checked<()> {
        if !self.mutable.contains(name) {
            return Err("assignment outside a local var");
        }
        let sort = self.names.get(name).ok_or("missing local")?.sort;
        let term = argument(word, sort, &self.names)?;
        if self.integer_locals.contains(name) && !term.integer {
            return Err("integer assignment conversion");
        }
        self.bind(name, &term);
        Ok(())
    }

    fn finish(&mut self, contract: &Contract) -> Checked<()> {
        let status = self.returned.unwrap_or(0);
        self.names
            .insert("status".into(), number(&status.to_string())?);
        self.names.remove("result");
        if contract.return_type == "boolean" {
            self.names.insert(
                "result".into(),
                Term::new(Sort::Bool, (status == 0).to_string()),
            );
        }
        Ok(())
    }
}

fn compatible(annotation: &str, term: &Term) -> bool {
    if annotation == "integer" {
        return term.integer;
    }
    let sort = term.sort;
    annotation.is_empty()
        || matches!(
            (annotation, sort),
            ("number", Sort::Real)
                | ("boolean", Sort::Bool)
                | ("string", Sort::Text)
                | ("null", Sort::Null)
        )
}

pub fn argument(word: &str, sort: Sort, names: &Names) -> Checked<Term> {
    let text = word
        .strip_prefix('"')
        .and_then(|inner| inner.strip_suffix('"'))
        .unwrap_or(word);
    if let Some(expansion) = text.strip_prefix('$') {
        if word == text && sort == Sort::Text {
            return Err("unquoted string expansion");
        }
        let name = expansion
            .strip_prefix('{')
            .and_then(|inner| inner.strip_suffix('}'))
            .unwrap_or(expansion);
        let term = names.get(name).ok_or("unsupported expansion")?;
        if term.sort == sort {
            return Ok(term.clone());
        }
        return Err("argument conversion");
    }
    if !text
        .bytes()
        .all(|byte| byte.is_ascii_alphanumeric() || b"-_+.".contains(&byte))
    {
        return Err("unsupported shell word");
    }
    match sort {
        Sort::Real => number(text),
        Sort::Bool if matches!(text, "true" | "false") => Ok(Term::new(sort, text)),
        Sort::Text => string(text),
        Sort::Bool | Sort::Null => Err("unsupported literal"),
    }
}

pub fn walk(mut paths: Vec<Path>, statements: &[Statement]) -> Checked<Vec<Path>> {
    for statement in statements {
        let mut next = Vec::new();
        for path in paths {
            match path.advance(statement) {
                Ok(successors) => next.extend(successors),
                Err(reason) => next.push(Path {
                    skipped: Some(reason),
                    ..Path::default()
                }),
            }
            if next.len() > 128 {
                return Err("too many paths");
            }
        }
        paths = next;
    }
    Ok(paths)
}

pub fn extract(contract: &Contract, body: &[Statement]) -> Checked<Vec<Path>> {
    let mut paths = walk(vec![Path::enter(contract)?], body)?;
    for path in &mut paths {
        if path.call.is_none() && path.skipped.is_none() {
            path.finish(contract)?;
        }
    }
    Ok(paths)
}
