//! The types and the errors of the operators of a lucash expression, for
//! the operands whose kinds lsc knows before a run. lsc uses the rules of
//! the runtime (`arithmetic` and `compare` in lucash-syntax), so an error
//! has the same text as at runtime.

use lucash_syntax::{
    arithmetic::{Arithmetic, arithmetic},
    expression::Expression,
    operators::{Operator, Scalar, compare},
    types::{Literal, Type},
};

use crate::expression_types::{Names, type_of};

/// The operators that calculate with two values.
const ARITHMETIC: [Operator; 5] = [
    Operator::Add,
    Operator::Subtract,
    Operator::Multiply,
    Operator::Divide,
    Operator::Remainder,
];

/// The operators that compare the order of two values.
const ORDER: [Operator; 4] = [
    Operator::Less,
    Operator::LessOrEqual,
    Operator::Greater,
    Operator::GreaterOrEqual,
];

/// Returns a value of the kind of a type, or `None` for a type of more
/// than one kind, such as a union or `any`.
fn scalar(found: &Type) -> Option<Scalar<'static>> {
    if let Type::String | Type::Literal(Literal::Text(_)) = found {
        return Some(Scalar::Text(""));
    }
    if let Type::Number | Type::Integer | Type::Literal(Literal::Number(_)) = found {
        return Some(Scalar::Number("1"));
    }
    if let Type::Boolean | Type::Literal(Literal::Boolean(_)) = found {
        return Some(Scalar::Boolean(true));
    }
    matches!(found, Type::Null).then_some(Scalar::Null)
}

/// Returns a value of the kind of an expression, if lsc knows its type.
fn known(expression: &Expression, names: &Names) -> Option<Scalar<'static>> {
    scalar(&type_of(expression, names)?)
}

/// Returns the type of an operator expression, or `None` if lsc cannot
/// tell.
pub fn operator_type(expression: &Expression, names: &Names) -> Option<Type> {
    if let Expression::Binary {
        operator,
        left,
        right,
    } = expression
        && ARITHMETIC.contains(operator)
    {
        let left_type = type_of(left, names)?;
        let right_type = type_of(right, names)?;
        let value = arithmetic(*operator, scalar(&left_type)?, scalar(&right_type)?).ok()?;
        return Some(match value {
            Arithmetic::Number(_) => {
                crate::integer_types::arithmetic_type(*operator, &left_type, &right_type)
            }
            Arithmetic::Text(_) => Type::String,
        });
    }
    if let Expression::Negate(operand) = expression {
        let operand_type = type_of(operand, names)?;
        return matches!(scalar(&operand_type)?, Scalar::Number(_))
            .then(|| crate::integer_types::negate_type(&operand_type));
    }
    if let Expression::TypeOf(_) = expression {
        return Some(Type::String);
    }
    if let Expression::Member { object, key } = expression {
        return member_type(&type_of(object, names)?, key);
    }
    conditional_type(expression, names)
}

fn conditional_type(expression: &Expression, names: &Names) -> Option<Type> {
    let Expression::Conditional {
        then, otherwise, ..
    } = expression
    else {
        return None;
    };
    let (then, otherwise) = (type_of(then, names)?, type_of(otherwise, names)?);
    if crate::integer_types::known_integer(&then) && crate::integer_types::known_integer(&otherwise)
    {
        return Some(Type::Integer);
    }
    if matches!(scalar(&then), Some(Scalar::Number(_)))
        && matches!(scalar(&otherwise), Some(Scalar::Number(_)))
    {
        return Some(Type::Number);
    }
    let widened = crate::expression_types::widen(&then);
    (widened == crate::expression_types::widen(&otherwise)).then_some(widened)
}

/// Returns the type of a field of an object, or the `length` of a string or
/// an array.
fn member_type(object: &Type, key: &str) -> Option<Type> {
    if key == "length"
        && let Type::String | Type::Literal(Literal::Text(_)) | Type::Array(_) = object
    {
        return Some(Type::Number);
    }
    let Type::Object(fields) = object else {
        return None;
    };
    let field = fields.iter().find(|field| field.name == key)?;
    (!field.optional).then(|| field.value.clone())
}

/// Returns the first error of an operator in the expression, where lsc
/// knows the kinds of its operands. The operands come before the operator.
pub fn operator_error(expression: &Expression, names: &Names) -> Option<String> {
    operands(expression)
        .into_iter()
        .find_map(|operand| operator_error(operand, names))
        .or_else(|| own_error(expression, names))
}

/// Returns the expressions in an expression whose values lsc knows: an
/// arrow function binds names that lsc does not know, so its body does not
/// count.
fn operands(expression: &Expression) -> Vec<&Expression> {
    if let Expression::Binary { left, right, .. } = expression {
        return vec![left, right];
    }
    if let Expression::Not(operand) | Expression::Negate(operand) | Expression::TypeOf(operand) =
        expression
    {
        return vec![operand];
    }
    if let Expression::Conditional {
        condition,
        then,
        otherwise,
    } = expression
    {
        return vec![condition, then, otherwise];
    }
    if let Expression::Member { object, .. } | Expression::Optional(object) = expression {
        return vec![object];
    }
    if let Expression::Index { object, index } = expression {
        return vec![object, index];
    }
    if let Expression::Array(items) = expression {
        return items.iter().collect();
    }
    if let Expression::Record(entries) = expression {
        return entries.iter().map(|(_key, value)| value).collect();
    }
    Vec::new()
}

/// Returns the error of the operator of the expression itself.
fn own_error(expression: &Expression, names: &Names) -> Option<String> {
    if let Expression::Binary {
        operator,
        left,
        right,
    } = expression
    {
        return binary_error(*operator, known(left, names), known(right, names));
    }
    if let Expression::Not(operand) = expression {
        return not_boolean(
            "`!` needs a boolean, but the value is",
            known(operand, names)?,
        );
    }
    if let Expression::Negate(operand) = expression {
        let kind = known(operand, names)?;
        return (!matches!(kind, Scalar::Number(_)))
            .then(|| format!("`-` needs a number, but the value is {}", kind.kind()));
    }
    let Expression::Conditional { condition, .. } = expression else {
        return None;
    };
    not_boolean(
        "the condition of `?` needs a boolean, but the value is",
        known(condition, names)?,
    )
}

/// Returns the error of a binary operator on operands of known kinds.
fn binary_error(
    operator: Operator,
    left: Option<Scalar<'static>>,
    right: Option<Scalar<'static>>,
) -> Option<String> {
    if operator == Operator::And || operator == Operator::Or {
        let message = |side: &str| {
            format!(
                "`{}` needs a boolean, but the {side} side is",
                operator.symbol()
            )
        };
        return left
            .and_then(|kind| not_boolean(&message("left"), kind))
            .or_else(|| right.and_then(|kind| not_boolean(&message("right"), kind)));
    }
    let (left, right) = (left?, right?);
    if ARITHMETIC.contains(&operator) {
        return arithmetic(operator, left, right).err();
    }
    ORDER
        .contains(&operator)
        .then(|| compare(operator, left, right).err())
        .flatten()
}

/// Returns the message with the kind after it, if the kind is not boolean.
fn not_boolean(message: &str, kind: Scalar<'static>) -> Option<String> {
    (!matches!(kind, Scalar::Boolean(_))).then(|| format!("{message} {}", kind.kind()))
}
