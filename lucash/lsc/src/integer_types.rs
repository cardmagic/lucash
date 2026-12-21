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

fn integer(expression: &Expression, names: &Names) -> bool {
    type_of(expression, names).is_some_and(|kind| known_integer(&kind))
}

pub fn arithmetic_type(
    operator: Operator,
    left: &Expression,
    right: &Expression,
    names: &Names,
) -> Type {
    if operator != Operator::Divide && integer(left, names) && integer(right, names) {
        Type::Integer
    } else {
        Type::Number
    }
}

pub fn negate_type(operand: &Expression, names: &Names) -> Type {
    if integer(operand, names) {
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
