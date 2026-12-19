//! The exports of a module, and the lines of a declaration file: the
//! exports of a module and the external commands.

use crate::{
    TypedFunction, declaration, module,
    signature::{self, identifier},
    types,
};

/// A name that a module exports.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Export {
    /// The exported name.
    pub name: String,
    /// The signature of an exported typed function.
    pub function: Option<TypedFunction>,
}

impl Export {
    fn function(function: TypedFunction) -> Self {
        Self {
            name: function.name.clone(),
            function: Some(function),
        }
    }

    fn value(name: &str) -> Self {
        Self {
            name: name.to_owned(),
            function: None,
        }
    }
}

/// Returns each export of a lucash module, in source order.
pub fn exports(source: &str) -> Vec<Export> {
    let heads = crate::contract_heads(source);
    source
        .lines()
        .zip(1..)
        .filter_map(|(line, number)| {
            let (_indent, form) = module::exported(line)?;
            if let Some(signature) = crate::signature_on(form, number, &heads) {
                return Some(Export::function(signature.typed_function()));
            }
            declaration::parse(form).map(|declaration| Export::value(declaration.name()))
        })
        .collect()
}

/// An external command that a declaration file declares:
/// `command name(parameters): type`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CommandDeclaration {
    /// The name and the parameter types of the command.
    pub function: TypedFunction,
    /// The type of the output, or empty text without one.
    pub return_type: String,
}

/// Returns the exports that a declaration file declares, each with its line
/// number, or the number of each line that is not a declaration.
///
/// Each line is blank, a comment, `export function name(parameters): type`
/// without a body, `export const name: type`, `export var name: type`, or
/// `command name(parameters): type` without a body.
pub fn declarations(source: &str) -> Result<Vec<(usize, Export)>, Vec<usize>> {
    let mut declared = Vec::new();
    let mut errors = Vec::new();
    for (text, line) in source.lines().zip(1..) {
        let text = text.trim();
        if text.is_empty() || text.starts_with('#') || command_line(text).is_some() {
            continue;
        }
        match declaration_line(text) {
            Some(export) => declared.push((line, export)),
            None => errors.push(line),
        }
    }
    if errors.is_empty() {
        Ok(declared)
    } else {
        Err(errors)
    }
}

/// Parses one declaration. A declaration has no body and no value.
fn declaration_line(text: &str) -> Option<Export> {
    let form = text.strip_prefix("export ")?;
    if form.contains(['{', '=']) {
        return None;
    }
    if form.starts_with("function ") {
        let with_body = format!("{form} {{}}");
        let signature = signature::parse(&with_body)?;
        return Some(Export::function(signature.typed_function()));
    }
    let (keyword, rest) = form.split_once(' ')?;
    if keyword != "const" && keyword != "var" {
        return None;
    }
    let (name, type_text) = rest.split_once(':')?;
    types::parse(type_text).ok()?;
    identifier(name.trim()).map(Export::value)
}

/// Returns each command that a declaration file declares, with its line
/// number. Each other line does not count.
pub fn commands(source: &str) -> Vec<(usize, CommandDeclaration)> {
    source
        .lines()
        .zip(1..)
        .filter_map(|(text, line)| Some((line, command_line(text.trim())?)))
        .collect()
}

/// Parses `command name(parameters): type`. The command has no body, and
/// the return type is optional.
fn command_line(text: &str) -> Option<CommandDeclaration> {
    let form = text.strip_prefix("command ")?;
    if form.contains('{') || !form.contains('(') {
        return None;
    }
    let head = format!("function {}", form.trim());
    let signature = signature::parse_head(&head)?;
    let return_type = signature.return_type().trim();
    if !return_type.is_empty() {
        types::parse(return_type).ok()?;
    }
    Some(CommandDeclaration {
        function: signature.typed_function(),
        return_type: return_type.to_owned(),
    })
}
