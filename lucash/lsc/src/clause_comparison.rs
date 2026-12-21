//! Compare contracts by parameter position, preserving literal text and member names.

use lucash_syntax::{
    contract::{Clause, Contract, ContractParameter},
    expression::{self, Expression, TemplatePart},
};

pub fn agree(implementation: Option<&Contract>, declaration: Option<&Contract>) -> bool {
    let clauses = |contract: Option<&Contract>| contract.map_or(0, |value| value.clauses.len());
    if clauses(implementation) != clauses(declaration) {
        return false;
    }
    let (Some(source), Some(header)) = (implementation, declaration) else {
        return true;
    };
    source
        .clauses
        .iter()
        .zip(&header.clauses)
        .all(|(left, right)| {
            if left.kind != right.kind {
                return false;
            }
            match (
                normalized(left, &source.parameters),
                normalized(right, &header.parameters),
            ) {
                (Some(first), Some(second)) => first == second,
                _ => left.expression == right.expression,
            }
        })
}

fn normalized(clause: &Clause, parameters: &[ContractParameter]) -> Option<Expression> {
    let mut parsed = expression::parse(&clause.expression).ok()?;
    let names = parameters
        .iter()
        .map(|parameter| parameter.name.as_str())
        .collect::<Vec<_>>();
    normalize(&mut parsed, &names);
    Some(parsed)
}

fn rename(name: &mut String, names: &[&str]) {
    if let Some(index) = names.iter().position(|parameter| *parameter == name) {
        *name = format!("#{index}");
    }
}

fn normalize(expression: &mut Expression, names: &[&str]) {
    let visit = |value: &mut Expression| normalize(value, names);
    match expression {
        Expression::Name(name) => rename(name, names),
        Expression::Template(parts) => template(parts, names),
        Expression::Array(items)
        | Expression::FunctionCall {
            arguments: items, ..
        } => items.iter_mut().for_each(visit),
        Expression::Record(fields) => fields.iter_mut().for_each(|(_, value)| visit(value)),
        Expression::Not(value)
        | Expression::Negate(value)
        | Expression::Optional(value)
        | Expression::TypeOf(value)
        | Expression::Member { object: value, .. } => visit(value),
        Expression::Binary { left, right, .. }
        | Expression::Index {
            object: left,
            index: right,
        } => [left, right].into_iter().for_each(|inner| visit(inner)),
        Expression::Call {
            receiver,
            arguments,
            ..
        } => {
            visit(receiver);
            arguments.iter_mut().for_each(visit);
        }
        Expression::Conditional {
            condition,
            then,
            otherwise,
        } => [condition, then, otherwise]
            .into_iter()
            .for_each(|inner| visit(inner)),
        Expression::Arrow { parameters, body } => arrow(body, parameters, names),
        Expression::Text(_) | Expression::Boolean(_) | Expression::Number(_) | Expression::Null => {
        }
    }
}

fn arrow(body: &mut Expression, parameters: &[String], names: &[&str]) {
    let mut visible = names.to_vec();
    for name in &mut visible {
        if parameters.iter().any(|bound| bound == name) {
            *name = "";
        }
    }
    normalize(body, &visible);
}

fn template(parts: &mut [TemplatePart], names: &[&str]) {
    for part in parts {
        match part {
            TemplatePart::Name(name) => rename(name, names),
            TemplatePart::Expression(expression) => normalize(expression, names),
            TemplatePart::Text(_) | TemplatePart::Command(_) => {}
        }
    }
}
