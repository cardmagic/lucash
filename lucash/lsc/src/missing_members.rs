//! Finds a member that a value does not have, where lsc knows the type of
//! the value for certain: a method that its kind does not have, a property
//! of a string, an array, a number, or a boolean, and a field that an
//! object type does not name. The methods and the properties come from the
//! table of `lucash_syntax::members`, so each error has the text of the
//! runtime.

use lucash_syntax::{
    expression::Expression,
    members::{self, Kind},
    types::{Field, Literal, Type},
};

use crate::expression_types::{Names, type_of};

#[cfg(test)]
mod column_tests;
mod columns;
#[cfg(test)]
mod quiet_tests;
mod sites;
#[cfg(test)]
mod tests;

pub use sites::errors;

/// A member that a value does not have.
struct Missing {
    /// The name of the method, the property, or the field.
    key: String,
    /// The number of accesses and calls with a `.` before it in the
    /// expression, in source order.
    index: usize,
    /// The error message.
    message: String,
}

/// Returns the first member in the expression that its value does not
/// have, in source order.
fn first_missing(expression: &Expression, names: &Names) -> Option<Missing> {
    Walk { members: 0 }.visit(expression, names)
}

/// A walk of an expression in source order. It counts each access and
/// each call after a `.`, so that an error can find its member in the
/// text.
struct Walk {
    members: usize,
}

impl Walk {
    /// Returns the first member in the expression that its value does not
    /// have. The parameters of an arrow function hide the names with the
    /// same names. A call checks its method after its receiver and before
    /// its arguments.
    fn visit(&mut self, expression: &Expression, names: &Names) -> Option<Missing> {
        if let Expression::Arrow { parameters, body } = expression {
            let mut inner = names.clone();
            for parameter in parameters {
                inner.remove(parameter);
            }
            return self.visit(body, &inner);
        }
        if let Expression::Call {
            receiver,
            method,
            arguments,
        } = expression
        {
            return self
                .visit(receiver, names)
                .or_else(|| self.member(method, method_message(receiver, method, names)))
                .or_else(|| {
                    arguments
                        .iter()
                        .find_map(|argument| self.visit(argument, names))
                });
        }
        let found = expression
            .children()
            .into_iter()
            .find_map(|child| self.visit(child, names));
        let Expression::Member { object, key } = expression else {
            return found;
        };
        found.or_else(|| self.member(key, field_message(object, key, names)))
    }

    /// Counts a member, and returns it as missing if it has an error.
    fn member(&mut self, key: &str, message: Option<String>) -> Option<Missing> {
        let index = self.members;
        self.members += 1;
        message.map(|message| Missing {
            key: key.to_owned(),
            index,
            message,
        })
    }
}

/// Returns the error for `object.key`, if the value does not have the key.
fn field_message(object: &Expression, key: &str, names: &Names) -> Option<String> {
    property_message(&receiver_type(object, names)?, key)
}

/// Returns the error for `receiver.method(…)`, if the value does not have
/// the method.
fn method_message(receiver: &Expression, method: &str, names: &Names) -> Option<String> {
    members::method_error(kind_of(&receiver_type(receiver, names)?)?, method)
}

/// Returns the type of the value before `.`. After `?.`, the value is not
/// `null`.
fn receiver_type(object: &Expression, names: &Names) -> Option<Type> {
    let Expression::Optional(inner) = object else {
        return type_of(object, names);
    };
    let mut kept: Vec<Type> = type_of(inner, names)?
        .members()
        .iter()
        .filter(|member| **member != Type::Null)
        .cloned()
        .collect();
    match kept.len() {
        0 => None,
        1 => kept.pop(),
        _many => Some(Type::Union(kept)),
    }
}

/// Returns the error for a read of `key` on a value of the type, or `None`
/// if the value has it or lsc cannot tell.
fn property_message(object: &Type, key: &str) -> Option<String> {
    let Type::Object(fields) = object else {
        return members::property_error(kind_of(object)?, key);
    };
    (!fields.iter().any(|field| field.name == key)).then(|| {
        let names: Vec<String> = fields.iter().map(field_name).collect();
        format!("a record {{ {} }} has no field `{key}`", names.join(", "))
    })
}

fn field_name(field: &Field) -> String {
    let mark = if field.optional { "?" } else { "" };
    format!("{}{mark}", field.name)
}

/// Returns the kind of each value of the type, or `None` for a type of more
/// than one kind, such as `string | null` or `any`.
pub fn kind_of(found: &Type) -> Option<Kind> {
    let mut kinds = found.members().iter().map(member_kind);
    let first = kinds.next().flatten()?;
    kinds.all(|kind| kind == Some(first)).then_some(first)
}

/// Returns the kind of a type that is not a union. The checks use `if let`,
/// so a new type has no kind until lsc learns it.
fn member_kind(found: &Type) -> Option<Kind> {
    if let Type::String | Type::Literal(Literal::Text(_)) = found {
        return Some(Kind::String);
    }
    if let Type::Number | Type::Literal(Literal::Number(_)) = found {
        return Some(Kind::Number);
    }
    if let Type::Boolean | Type::Literal(Literal::Boolean(_)) = found {
        return Some(Kind::Boolean);
    }
    if let Type::Array(_) = found {
        return Some(Kind::Array);
    }
    matches!(found, Type::Record(..) | Type::Object(_)).then_some(Kind::Record)
}
