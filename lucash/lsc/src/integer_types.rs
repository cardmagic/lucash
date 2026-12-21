//! Type refinements for exact integer expressions and annotated literals.

use crate::expression_types::{Names, type_of};
use lucash_syntax::{
    expression::{Expression, Operator},
    types::{Field, Type, assignable},
};

pub fn known_integer(kind: &Type) -> bool {
    if let Type::Union(members) = kind {
        return !members.is_empty() && members.iter().all(known_integer);
    }
    matches!(kind, Type::Integer | Type::Literal(_)) && assignable(kind, &Type::Integer)
}

pub fn arithmetic_type(operator: Operator, left: &Type, right: &Type) -> Type {
    if operator == Operator::Divide {
        return if exact_literal_quotient(left, right).is_some() {
            Type::Integer
        } else {
            Type::Number
        };
    }
    if known_integer(left) && known_integer(right) {
        Type::Integer
    } else {
        Type::Number
    }
}

fn exact_literal_quotient(left: &Type, right: &Type) -> Option<i128> {
    let Type::Literal(lucash_syntax::types::Literal::Number(left)) = left else {
        return None;
    };
    let Type::Literal(lucash_syntax::types::Literal::Number(right)) = right else {
        return None;
    };
    exact_quotient(left, right)
}

pub fn exact_quotient(left: &str, right: &str) -> Option<i128> {
    let left = left.parse::<i128>().ok()?;
    let right = right.parse::<i128>().ok()?;
    (left.checked_rem(right) == Some(0))
        .then(|| left.checked_div(right))
        .flatten()
}

pub fn widen_mutable(found: &Type) -> Type {
    match found {
        Type::Integer => Type::Number,
        Type::Array(element) => Type::Array(Box::new(widen_mutable(element))),
        Type::Record(key, value) => Type::Record(key.clone(), Box::new(widen_mutable(value))),
        Type::Object(fields) => Type::Object(
            fields
                .iter()
                .map(|field| Field {
                    value: widen_mutable(&field.value),
                    ..field.clone()
                })
                .collect(),
        ),
        Type::Union(members) => {
            crate::expression_types::widen(&union(members.iter().map(widen_mutable).collect()))
        }
        Type::String
        | Type::Number
        | Type::Boolean
        | Type::Null
        | Type::Any
        | Type::Unknown
        | Type::Block
        | Type::Literal(_)
        | Type::Alias(_) => crate::expression_types::widen(found),
    }
}

pub fn negate_type(operand: &Type) -> Type {
    if let Type::Literal(lucash_syntax::types::Literal::Number(value)) = operand {
        return value
            .parse::<i128>()
            .ok()
            .and_then(i128::checked_neg)
            .map_or(Type::Number, |negated| {
                Type::Literal(lucash_syntax::types::Literal::Number(negated.to_string()))
            });
    }
    if known_integer(operand) {
        Type::Integer
    } else {
        Type::Number
    }
}

pub fn structured_literal_fits(expression: &Expression, expected: &Type, names: &Names) -> bool {
    let Some(source) = refined_shape(expression, names) else {
        return false;
    };
    expression_is_structured(expression) && assignable(&source, expected)
}

const fn expression_is_structured(expression: &Expression) -> bool {
    matches!(expression, Expression::Array(_) | Expression::Record(_))
}

fn refined_shape(expression: &Expression, names: &Names) -> Option<Type> {
    if let Expression::Array(items) = expression {
        let elements = items
            .iter()
            .map(|item| refined_shape(item, names))
            .collect::<Option<Vec<_>>>()?;
        return Some(Type::Array(Box::new(union(elements))));
    }
    if let Expression::Record(entries) = expression {
        let fields = entries
            .iter()
            .map(|(key, value)| {
                Some(Field {
                    name: key.clone(),
                    value: refined_shape(value, names)?,
                    optional: false,
                })
            })
            .collect::<Option<Vec<_>>>()?;
        return Some(Type::Object(fields));
    }
    let found = type_of(expression, names)?;
    if known_integer(&found) {
        Some(Type::Integer)
    } else {
        Some(crate::expression_types::widen(&found))
    }
}

fn union(elements: Vec<Type>) -> Type {
    match elements.as_slice() {
        [] => Type::Any,
        [single] => single.clone(),
        _ => Type::Union(elements),
    }
}
