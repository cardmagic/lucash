//! Checks the clauses of each function with a contract: each clause must
//! be an expression, and it can use only the names that it can see.

use lucash_syntax::{
    contract::{Clause, ClauseKind, Contract, Opening, contracts},
    expression::{self, Expression, TemplatePart},
};

use crate::Diagnostic;

/// The names that the outcome of a call gives to an `ensures` clause.
const OUTCOME_NAMES: [&str; 2] = ["status", "result"];

/// Returns the errors in the contracts of a script.
pub fn check(file: &str, source: &str) -> Vec<Diagnostic> {
    let lines: Vec<&str> = source.lines().collect();
    contracts(source)
        .iter()
        .flat_map(|contract| contract_errors(file, contract, &lines))
        .collect()
}

/// Returns the errors at the clauses of a declaration file, as a line,
/// column, and message. A declaration has no body, so only its clauses and
/// its outcome parameters are checked.
pub fn declaration_errors(source: &str) -> Vec<(usize, usize, String)> {
    let lines: Vec<&str> = source.lines().collect();
    contracts(source)
        .iter()
        .flat_map(|contract| clause_errors(contract, &lines))
        .collect()
}

fn contract_errors(file: &str, contract: &Contract, lines: &[&str]) -> Vec<Diagnostic> {
    if let Opening::Missing(line) = contract.opening {
        return missing_brace(file, contract, line, lines)
            .into_iter()
            .collect();
    }
    clause_errors(contract, lines)
        .into_iter()
        .map(|(line, column, message)| Diagnostic::at(file, line, column, message))
        .collect()
}

/// Returns the errors at the clauses of a contract and at its outcome
/// parameters, each as a line, column, and message.
fn clause_errors(contract: &Contract, lines: &[&str]) -> Vec<(usize, usize, String)> {
    let mut errors = outcome_parameters(contract, lines);
    errors.extend(
        contract
            .clauses
            .iter()
            .filter_map(|clause| clause_error(contract, clause))
            .map(ClauseError::parts),
    );
    errors
}

/// Returns the error for a signature whose next line is not a clause and
/// not `{`. A signature without clauses and without a return type can be a
/// bash form, so it gets no error here.
fn missing_brace(
    file: &str,
    contract: &Contract,
    line: usize,
    lines: &[&str],
) -> Option<Diagnostic> {
    if contract.clauses.is_empty() && contract.return_type.is_empty() {
        return None;
    }
    let message = format!(
        "expected `requires`, `ensures`, or `{{` after the signature of `{}`",
        contract.name
    );
    Some(Diagnostic::at(
        file,
        line,
        first_column(lines, line),
        message,
    ))
}

/// Returns an error for each parameter named `status` or `result` in a
/// function with an `ensures` clause. In the clause, those names mean the
/// outcome of the call.
fn outcome_parameters(contract: &Contract, lines: &[&str]) -> Vec<(usize, usize, String)> {
    if !contract.has_ensures() {
        return Vec::new();
    }
    let head = lines
        .get(contract.line.saturating_sub(1))
        .copied()
        .unwrap_or_default();
    contract
        .parameters
        .iter()
        .filter(|parameter| OUTCOME_NAMES.contains(&parameter.name.as_str()))
        .map(|parameter| {
            let message = format!(
                "a function with an `ensures` clause cannot have a parameter named `{}`",
                parameter.name
            );
            (contract.line, column_of(head, &parameter.name), message)
        })
        .collect()
}

/// An error at a clause.
struct ClauseError<'clause> {
    clause: &'clause Clause,
    message: String,
}

impl ClauseError<'_> {
    fn parts(self) -> (usize, usize, String) {
        (self.clause.line, self.clause.column, self.message)
    }
}

fn clause_error<'clause>(
    contract: &Contract,
    clause: &'clause Clause,
) -> Option<ClauseError<'clause>> {
    let message = match expression::parse(&clause.expression) {
        Ok(parsed) => free_names(&parsed, &[])
            .iter()
            .find_map(|name| name_error(contract, clause.kind, name))
            .or_else(|| effect_error(&parsed))?,
        Err(error) => format!("cannot read the clause: {error}"),
    };
    Some(ClauseError { clause, message })
}

fn name_error(contract: &Contract, kind: ClauseKind, name: &str) -> Option<String> {
    if contract
        .parameters
        .iter()
        .any(|parameter| parameter.name == name)
    {
        return None;
    }
    match (kind, name) {
        (ClauseKind::Requires, "status" | "result") => Some(format!(
            "a `requires` clause cannot use `{name}`: the body has not run"
        )),
        (ClauseKind::Ensures, "status") => None,
        (ClauseKind::Ensures, "result") => contract
            .return_type
            .is_empty()
            .then(|| String::from("`result` needs a return type")),
        (ClauseKind::Requires | ClauseKind::Ensures, _) => Some(format!(
            "`{name}` is not a parameter of `{}`",
            contract.name
        )),
    }
}

/// Returns the error for the first call or command substitution in a
/// clause. Only the value of a `const` or `var` can run them.
fn effect_error(expression: &Expression) -> Option<String> {
    if let Expression::FunctionCall { name, .. } = expression {
        return Some(format!(
            "a call of `{name}` can run only in the value of a const or var"
        ));
    }
    if let Expression::Template(parts) = expression {
        let command = parts.iter().find_map(|part| match part {
            TemplatePart::Command(command) => Some(command),
            TemplatePart::Text(_) | TemplatePart::Name(_) | TemplatePart::Expression(_) => None,
        });
        if let Some(command) = command {
            return Some(format!(
                "`$({command})` can run only in the value of a const or var"
            ));
        }
    }
    expression.children().into_iter().find_map(effect_error)
}

/// Returns each name that the expression uses and does not bind, in
/// source order.
pub fn free_names(expression: &Expression, bound: &[&str]) -> Vec<String> {
    let free = |name: &String| (!bound.contains(&name.as_str())).then(|| name.clone());
    if let Expression::Name(name) = expression {
        return free(name).into_iter().collect();
    }
    if let Expression::Template(parts) = expression {
        return parts
            .iter()
            .flat_map(|part| match part {
                TemplatePart::Name(name) => free(name).into_iter().collect(),
                TemplatePart::Expression(inner) => free_names(inner, bound),
                TemplatePart::Text(_) | TemplatePart::Command(_) => Vec::new(),
            })
            .collect();
    }
    if let Expression::Arrow { parameters, body } = expression {
        let mut inner: Vec<&str> = bound.to_vec();
        inner.extend(parameters.iter().map(String::as_str));
        return free_names(body, &inner);
    }
    expression
        .children()
        .into_iter()
        .flat_map(|child| free_names(child, bound))
        .collect()
}

fn first_column(lines: &[&str], line: usize) -> usize {
    let text = lines
        .get(line.saturating_sub(1))
        .copied()
        .unwrap_or_default();
    text.chars()
        .take_while(|character| character.is_whitespace())
        .count()
        + 1
}

fn column_of(text: &str, name: &str) -> usize {
    text.find(name)
        .and_then(|offset| text.get(..offset))
        .map_or(1, |before| before.chars().count() + 1)
}
