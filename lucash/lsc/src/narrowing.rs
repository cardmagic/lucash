//! Narrowing (section 6.2 of the spec): in a branch of `if (condition) {`,
//! a condition such as `typeof x == "number"` or `x != null` gives `x` a
//! smaller type.
//!
//! lsc finds the branches in the source lines: a line that ends with `{`
//! opens a block, and a line that starts with `}` closes the innermost
//! block. `} else {` closes the branch of the condition and opens the
//! branch where the condition is false.

use lucash_syntax::types::{Literal, Type};

use crate::expression_types::Names;

/// A condition that narrows one name.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Guard {
    /// `typeof x == "kind"`.
    TypeOf(String),
    /// `typeof x != "kind"`.
    NotTypeOf(String),
    /// `x != null`.
    NotNull,
    /// `x == null`.
    Null,
}

impl Guard {
    /// Returns the guard of the branch where this guard is false.
    pub fn not(guard: &Self) -> Self {
        match guard {
            Self::TypeOf(kind) => Self::NotTypeOf(kind.clone()),
            Self::NotTypeOf(kind) => Self::TypeOf(kind.clone()),
            Self::NotNull => Self::Null,
            Self::Null => Self::NotNull,
        }
    }
}

/// The lines of one branch, with the names that its condition narrows.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Region {
    /// The first line of the branch body, from 1.
    pub first_line: usize,
    /// The last line of the branch body.
    pub last_line: usize,
    /// Each narrowed name, with its guard.
    pub guards: Vec<(String, Guard)>,
}

/// One open block: the line that opens it, and the guards of a branch.
struct Open {
    line: usize,
    guards: Vec<(String, Guard)>,
}

/// Returns each branch of the source whose condition narrows a name, in
/// the order of their first lines.
pub fn regions(source: &str) -> Vec<Region> {
    let mut open: Vec<Open> = Vec::new();
    let mut found = Vec::new();
    for (text, line) in source.lines().zip(1..) {
        let text = text.trim();
        let closes = text.starts_with('}');
        if closes && let Some(block) = open.pop() {
            push_region(&mut found, &block, line);
            if let Some(next) = else_branch(text, &block, line) {
                open.push(next);
                continue;
            }
        }
        if opens(text) && !closes {
            let guards = text
                .strip_prefix("if (")
                .and_then(|rest| rest.strip_suffix(") {"))
                .map(guards)
                .unwrap_or_default();
            open.push(Open { line, guards });
        }
    }
    found.sort_by_key(|region| region.first_line);
    found
}

fn opens(text: &str) -> bool {
    text.ends_with('{') || (text.ends_with('|') && text.contains("{ |"))
}

fn push_region(found: &mut Vec<Region>, block: &Open, closing_line: usize) {
    if block.guards.is_empty() || closing_line <= block.line + 1 {
        return;
    }
    found.push(Region {
        first_line: block.line + 1,
        last_line: closing_line - 1,
        guards: block.guards.clone(),
    });
}

/// Returns the block that `} else {` or `} else if (condition) {` opens.
/// The `else` branch of a condition with one guard gets the opposite guard.
fn else_branch(text: &str, closed: &Open, line: usize) -> Option<Open> {
    let rest = text
        .strip_prefix('}')?
        .trim_start()
        .strip_prefix("else")?
        .trim();
    if rest == "{" {
        let guards = match closed.guards.as_slice() {
            [(name, guard)] => vec![(name.clone(), Guard::not(guard))],
            _other => Vec::new(),
        };
        return Some(Open { line, guards });
    }
    let condition = rest.strip_prefix("if (")?.strip_suffix(") {")?;
    Some(Open {
        line,
        guards: guards(condition),
    })
}

/// Returns the guards of a condition: each part of an `&&` must narrow a
/// name, else the condition narrows nothing.
fn guards(condition: &str) -> Vec<(String, Guard)> {
    if condition.contains("||") {
        return Vec::new();
    }
    condition
        .split("&&")
        .map(|part| guard(part.trim()))
        .collect::<Option<Vec<_>>>()
        .unwrap_or_default()
}

fn guard(part: &str) -> Option<(String, Guard)> {
    if let Some(rest) = part.strip_prefix("typeof ") {
        let (name, compared) = comparison(rest)?;
        let kind = compared
            .text
            .strip_prefix('"')?
            .strip_suffix('"')?
            .to_owned();
        let guard = if compared.equal {
            Guard::TypeOf(kind)
        } else {
            Guard::NotTypeOf(kind)
        };
        return Some((name.to_owned(), guard));
    }
    let (left, compared) = comparison(part)?;
    let name = match (left, compared.text) {
        (name, "null") | ("null", name) => identifier(name)?,
        _other => return None,
    };
    let guard = if compared.equal {
        Guard::Null
    } else {
        Guard::NotNull
    };
    Some((name.to_owned(), guard))
}

/// The right side of `==` or `!=`.
struct Compared<'text> {
    text: &'text str,
    equal: bool,
}

fn comparison(text: &str) -> Option<(&str, Compared<'_>)> {
    let (left, right, equal) = text
        .split_once("==")
        .map(|(left, right)| (left, right, true))
        .or_else(|| {
            text.split_once("!=")
                .map(|(left, right)| (left, right, false))
        })?;
    let left = left.trim();
    let right = right.trim();
    let name = if left == "null" {
        left
    } else {
        identifier(left)?
    };
    Some((name, Compared { text: right, equal }))
}

/// Returns the type that a guard leaves of a type. A guard that leaves no
/// member keeps the type.
pub fn narrow(declared: &Type, guard: &Guard) -> Type {
    let members: Vec<Type> = declared
        .members()
        .iter()
        .flat_map(|member| kept(member, guard))
        .collect();
    match members.as_slice() {
        [] => declared.clone(),
        [only] => only.clone(),
        _many => Type::Union(members),
    }
}

fn kept(member: &Type, guard: &Guard) -> Vec<Type> {
    if matches!(member, Type::Any | Type::Unknown) {
        return match guard {
            Guard::TypeOf(kind) => kind_type(kind).members().to_vec(),
            Guard::Null => vec![Type::Null],
            Guard::NotTypeOf(_) | Guard::NotNull => vec![member.clone()],
        };
    }
    let keeps = match guard {
        Guard::TypeOf(kind) => kind_of(member) == Some(kind.as_str()),
        Guard::NotTypeOf(kind) => kind_of(member) != Some(kind.as_str()),
        Guard::NotNull => *member != Type::Null,
        Guard::Null => *member == Type::Null,
    };
    if keeps {
        vec![member.clone()]
    } else {
        Vec::new()
    }
}

/// Returns the text if it is a bash variable name.
fn identifier(text: &str) -> Option<&str> {
    let mut characters = text.chars();
    let first = characters.next()?;
    let valid = (first == '_' || first.is_ascii_alphabetic())
        && characters.all(|character| character == '_' || character.is_ascii_alphanumeric());
    valid.then_some(text)
}

/// Returns the name that `typeof` gives for the values of a type.
const fn kind_of(member: &Type) -> Option<&'static str> {
    match member {
        Type::String | Type::Block | Type::Literal(Literal::Text(_)) => Some("string"),
        Type::Number | Type::Integer | Type::Literal(Literal::Number(_)) => Some("number"),
        Type::Boolean | Type::Literal(Literal::Boolean(_)) => Some("boolean"),
        Type::Null => Some("null"),
        Type::Array(_) | Type::Record(..) | Type::Object(_) => Some("object"),
        Type::Any | Type::Unknown | Type::Union(_) | Type::Alias(_) => None,
    }
}

fn kind_type(kind: &str) -> Type {
    match kind {
        "string" => Type::String,
        "number" => Type::Number,
        "boolean" => Type::Boolean,
        "null" => Type::Null,
        "object" => Type::Union(vec![
            Type::Array(Box::new(Type::Any)),
            Type::Record(Box::new(Type::String), Box::new(Type::Any)),
        ]),
        _other => Type::Unknown,
    }
}

/// Returns the names with the guards of each region that holds the line,
/// from the outer region to the inner one.
pub fn narrowed_names(names: &Names, regions: &[Region], line: usize) -> Names {
    let mut narrowed = names.clone();
    let holding = regions
        .iter()
        .filter(|region| region.first_line <= line && line <= region.last_line);
    for (name, guard) in holding.flat_map(|region| region.guards.iter()) {
        if let Some(declared) = narrowed.get_mut(name) {
            *declared = narrow(declared, guard);
        }
    }
    narrowed
}
