//! The resolution of the alias names in a type.

use crate::types::{Field, Type};

/// The names of the built-in types, which an alias cannot have.
pub const BUILT_IN_NAMES: [&str; 11] = [
    "string", "number", "integer", "boolean", "null", "any", "unknown", "block", "true", "false",
    "Record",
];

/// Returns the type with each alias name replaced by the type that
/// `lookup` gives for it. The types of a lookup have no alias names, so a
/// resolution never loops. A union in a union becomes one union.
pub fn resolve(declared: &Type, lookup: &dyn Fn(&str) -> Option<Type>) -> Result<Type, String> {
    Ok(match declared {
        Type::Alias(name) => lookup(name).ok_or_else(|| format!("unknown type `{name}`"))?,
        Type::Array(element) => Type::Array(Box::new(resolve(element, lookup)?)),
        Type::Record(key, value) => Type::Record(
            Box::new(resolve(key, lookup)?),
            Box::new(resolve(value, lookup)?),
        ),
        Type::Object(fields) => Type::Object(
            fields
                .iter()
                .map(|field| {
                    Ok(Field {
                        value: resolve(&field.value, lookup)?,
                        ..field.clone()
                    })
                })
                .collect::<Result<_, String>>()?,
        ),
        Type::Union(members) => Type::Union(
            members
                .iter()
                .map(|member| resolve(member, lookup).map(|resolved| resolved.members().to_vec()))
                .collect::<Result<Vec<_>, String>>()?
                .concat(),
        ),
        Type::String
        | Type::Number
        | Type::Integer
        | Type::Boolean
        | Type::Null
        | Type::Any
        | Type::Unknown
        | Type::Block
        | Type::Literal(_) => declared.clone(),
    })
}
