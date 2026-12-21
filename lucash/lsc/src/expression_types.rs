//! The types of lucash expressions, and the check of the value of each
//! `const` or `var` with a type against its type.

use std::collections::BTreeMap;

use lucash_syntax::{
    expression::{self, Expression, Operator},
    types::{Field, Literal, Type, assignable},
};

use crate::{
    Diagnostic,
    aliases::Aliases,
    calls::Found,
    narrowing::{Region, narrowed_names},
};

/// Makes the result type of a method.
type ResultType = fn() -> Type;

/// The methods whose result has a type that does not depend on the
/// receiver.
const METHOD_TYPES: [(&str, ResultType); 11] = [
    ("startsWith", || Type::Boolean),
    ("endsWith", || Type::Boolean),
    ("includes", || Type::Boolean),
    ("some", || Type::Boolean),
    ("every", || Type::Boolean),
    ("join", || Type::String),
    ("trim", || Type::String),
    ("toUpperCase", || Type::String),
    ("toLowerCase", || Type::String),
    ("split", || Type::Array(Box::new(Type::String))),
    ("keys", || Type::Array(Box::new(Type::String))),
];

/// The methods whose result has the type of the receiver.
const SAME_TYPE_METHODS: [&str; 4] = ["filter", "slice", "sort", "each"];

/// The types of the names that `const` and `var` declare.
pub type Names = BTreeMap<String, Type>;

/// Returns the type of an expression, or `None` if lsc cannot tell. A name
/// that `const` or `var` did not declare has no type.
pub fn type_of(expression: &Expression, names: &Names) -> Option<Type> {
    if let Some(literal) = literal_type(expression) {
        return Some(literal);
    }
    if let Expression::Name(name) = expression {
        return names.get(name).cloned();
    }
    if let Expression::Array(items) = expression {
        return Some(array_type(items, names));
    }
    if let Expression::Record(entries) = expression {
        return Some(object_type(entries, names));
    }
    if let Expression::Call {
        receiver, method, ..
    } = expression
    {
        return method_type(&type_of(receiver, names)?, method);
    }
    if let Some(found) = crate::operator_types::operator_type(expression, names) {
        return Some(found);
    }
    is_boolean(expression).then_some(Type::Boolean)
}

/// Returns the type of a literal. The checks use `if let`, so a new kind of
/// expression has no type until lsc learns it.
fn literal_type(expression: &Expression) -> Option<Type> {
    if let Expression::Text(text) = expression {
        return Some(Type::Literal(Literal::Text(text.clone())));
    }
    if let Expression::Number(number) = expression {
        return Some(Type::Literal(Literal::Number(number.clone())));
    }
    if let Expression::Boolean(flag) = expression {
        return Some(Type::Literal(Literal::Boolean(*flag)));
    }
    if matches!(expression, Expression::Template(_)) {
        return Some(Type::String);
    }
    matches!(expression, Expression::Null).then_some(Type::Null)
}

const fn is_boolean(expression: &Expression) -> bool {
    let Expression::Binary { operator, .. } = expression else {
        return matches!(expression, Expression::Not(_));
    };
    matches!(
        operator,
        Operator::Or
            | Operator::And
            | Operator::Equal
            | Operator::NotEqual
            | Operator::Less
            | Operator::LessOrEqual
            | Operator::Greater
            | Operator::GreaterOrEqual
    )
}

fn array_type(items: &[Expression], names: &Names) -> Type {
    let mut members: Vec<Type> = Vec::new();
    for item in items {
        let element = type_of(item, names).map_or(Type::Any, |found| widen(&found));
        for member in element.members() {
            if !members.contains(member) {
                members.push(member.clone());
            }
        }
    }
    let element = match members.len() {
        0 => Type::Any,
        1 => members.pop().unwrap_or(Type::Any),
        _many => Type::Union(members),
    };
    Type::Array(Box::new(element))
}

fn object_type(entries: &[(String, Expression)], names: &Names) -> Type {
    Type::Object(
        entries
            .iter()
            .map(|(name, value)| Field {
                name: name.clone(),
                value: type_of(value, names).map_or(Type::Any, |found| widen(&found)),
                optional: false,
            })
            .collect(),
    )
}

/// Returns the type of the result of a method. A method that the receiver
/// does not have gives no type.
fn method_type(receiver: &Type, method: &str) -> Option<Type> {
    if crate::missing_members::kind_of(receiver).is_some_and(|kind| !kind.has_method(method)) {
        return None;
    }
    if SAME_TYPE_METHODS.contains(&method) && matches!(receiver, Type::Array(_)) {
        return Some(receiver.clone());
    }
    if method == "map" && matches!(receiver, Type::Array(_)) {
        return Some(Type::Array(Box::new(Type::Any)));
    }
    METHOD_TYPES
        .iter()
        .find(|(name, _result)| *name == method)
        .map(|(_name, result)| result())
}

/// Returns the type of a `var`: a literal type becomes its primitive type,
/// because a later assignment can change the value.
pub fn widen(found: &Type) -> Type {
    match found {
        Type::Literal(Literal::Text(_)) => Type::String,
        Type::Literal(Literal::Number(_)) => Type::Number,
        Type::Literal(Literal::Boolean(_)) => Type::Boolean,
        Type::Union(members) => {
            let mut widened: Vec<Type> = Vec::new();
            for member in members.iter().map(widen) {
                if !widened.contains(&member) {
                    widened.push(member);
                }
            }
            if widened.len() == 1 {
                return widened.pop().unwrap_or(Type::Any);
            }
            Type::Union(widened)
        }
        Type::String
        | Type::Number
        | Type::Integer
        | Type::Boolean
        | Type::Null
        | Type::Any
        | Type::Unknown
        | Type::Block
        | Type::Array(_)
        | Type::Record(..)
        | Type::Object(_)
        | Type::Alias(_) => found.clone(),
    }
}

/// Returns an error for each `const` or `var` with a type whose value has a
/// type that is not assignable to it. Text with an expansion converts at
/// runtime, so it is never an error. The names of the declarations before
/// a value give the types of the names in it, and each region of an `if`
/// that holds the value narrows them.
pub fn errors(
    file: &str,
    found: &Found<'_>,
    aliases: &Aliases,
    regions: &[Region],
) -> Vec<Diagnostic> {
    let mut names = Names::new();
    let mut diagnostics = Vec::new();
    for command in &found.commands {
        let Some(declaration) = Declaration::of(command) else {
            continue;
        };
        let visible = narrowed_names(&names, regions, declaration.line);
        let parsed = expression::parse(&declaration.expression).ok();
        if let Some(message) = parsed
            .as_ref()
            .and_then(|parsed| crate::operator_types::operator_error(parsed, &visible))
        {
            diagnostics.push(Diagnostic::at(
                file,
                declaration.line,
                declaration.column,
                message,
            ));
        }
        let converts = matches!(parsed, Some(Expression::Template(_)));
        let value = parsed.as_ref().and_then(|parsed| type_of(parsed, &visible));
        if declaration.type_text.is_empty() {
            let kept = value.map(|value_type| declaration.untyped(&value_type));
            update(&mut names, declaration.name, kept);
            continue;
        }
        let declared = aliases.type_of(&declaration.type_text);
        if let (Some(value), Some(declared)) = (&value, &declared)
            && !converts
            && !assignable(value, declared)
            && !parsed.as_ref().is_some_and(|expr| {
                crate::integer_types::structured_literal_fits(expr, declared, &visible)
            })
        {
            diagnostics.push(declaration.error(file, value, declared));
        }
        update(&mut names, declaration.name, declared);
    }
    diagnostics
}

fn update(names: &mut Names, name: &str, found: Option<Type>) {
    match found {
        Some(found) => names.insert(name.to_owned(), found),
        None => names.remove(name),
    };
}

/// The words of a translated `const` or `var`:
/// `__lucash_declare KIND NAME TYPE EXPRESSION FILE LINE`.
pub struct Declaration<'program> {
    pub kind: String,
    pub name: &'program str,
    pub type_text: String,
    pub expression: String,
    pub line: usize,
    column: usize,
}

impl<'program> Declaration<'program> {
    /// Returns the declaration of a `__lucash_declare` command, or `None`
    /// for another command.
    pub fn of(command: &'program brush_parser::ast::SimpleCommand) -> Option<Self> {
        let command_name = command.word_or_name.as_ref()?;
        if command_name.value != "__lucash_declare" {
            return None;
        }
        let mut words = crate::arguments(command);
        let kind = brush_parser::unquote_str(&words.next()?.value);
        let name = words.next()?.value.as_str();
        let type_text = brush_parser::unquote_str(&words.next()?.value);
        let expression = brush_parser::unquote_str(&words.next()?.value);
        let start = &command_name.loc.as_ref()?.start;
        Some(Self {
            kind,
            name,
            type_text,
            expression,
            line: start.line,
            column: start.column,
        })
    }

    /// Returns the type of a name without a type: a `const` keeps its
    /// literal type, and a `var` widens it.
    fn untyped(&self, found: &Type) -> Type {
        if self.kind == "var" {
            return crate::integer_types::widen_mutable(found);
        }
        found.clone()
    }

    fn error(&self, file: &str, value: &Type, declared: &Type) -> Diagnostic {
        let message = format!(
            "`{}` must be {}, but the value is {}",
            self.name,
            declared.noun(),
            value.noun()
        );
        Diagnostic::at(file, self.line, self.column, message)
    }
}
