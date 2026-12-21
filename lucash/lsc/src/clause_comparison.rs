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

#[cfg(test)]
mod tests {
    fn clauses(source: &str) -> String {
        source
            .lines()
            .skip(1)
            .take(2)
            .map(|line| format!("`{}`", line.trim()))
            .collect::<Vec<_>>()
            .join(", ")
    }

    #[test]
    fn clauses_match_parameter_positions_without_renaming_strings_or_members() {
        let module = r#"export function fits(first: string, second: string): boolean
  requires first.length > 0 && second != "first"
  ensures result == ("$first" == second)
{
  return 0
}
"#;
        let declaration = r#"export function fits(second: string, length: string): boolean
  requires second.length > 0 && length != "first"
  ensures result == ("$second" == length)
"#;
        let problems = |text: &str| {
            crate::declaration_file::problems(
                text,
                module,
                "lib.lsh",
                std::path::Path::new("lib.lsh"),
            )
        };
        let errors = problems(declaration);
        assert!(errors.is_empty(), "{errors:?}");
        for changed in [
            declaration.replace("second.length", "length.length"),
            declaration.replace("\"first\"", "\"second\""),
            declaration.replace("$second", "$length"),
        ] {
            assert_eq!(
                problems(&changed),
                [(
                    1,
                    1,
                    format!(
                        "`fits` has the clauses {} in lib.lsh, but {} here",
                        clauses(module),
                        clauses(&changed)
                    )
                )]
            );
        }
    }
}
