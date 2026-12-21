//! The exports of a module, and the lines of a declaration file: the
//! exports of a module and the external commands.

use std::collections::BTreeMap;

use crate::{
    TypedFunction,
    contract::{self, Clause},
    declaration, module,
    signature::{self, identifier},
    type_alias, types,
};

/// A name that a module exports.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Export {
    /// The exported name.
    pub name: String,
    /// The signature of an exported typed function.
    pub function: Option<TypedFunction>,
    /// The text of the type of an exported type alias.
    pub alias: Option<String>,
}

impl Export {
    fn function(function: TypedFunction) -> Self {
        Self {
            name: function.name.clone(),
            function: Some(function),
            alias: None,
        }
    }

    fn value(name: &str) -> Self {
        Self {
            name: name.to_owned(),
            function: None,
            alias: None,
        }
    }

    fn alias(name: &str, type_text: &str) -> Self {
        Self {
            name: name.to_owned(),
            function: None,
            alias: Some(type_text.to_owned()),
        }
    }
}

/// Returns each export of a lucash module, in source order.
pub fn exports(source: &str) -> Vec<Export> {
    let heads = crate::functions::contract_heads(source);
    source
        .lines()
        .zip(1..)
        .filter_map(|(line, number)| {
            let (_indent, form) = module::exported(line)?;
            if let Some(signature) = crate::functions::signature_on(form, number, &heads) {
                return Some(Export::function(signature.typed_function()));
            }
            if let Some(alias) = type_alias::parse(form) {
                return Some(Export::alias(alias.name(), alias.type_text()));
            }
            declaration::parse(form).map(|declaration| Export::value(declaration.name()))
        })
        .collect()
}

/// Returns the error for an import that lists a name that the module does
/// not export. The runtime and `lsc` give the same text.
pub fn missing_export(specifier: &str, name: &str) -> String {
    format!("\"{specifier}\" does not export `{name}`")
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
/// number, or the number of each line that is not a declaration or a clause
/// of one.
///
/// Each line is blank, a comment, `export function name(parameters): type`
/// without a body, `export const name: type`, `export var name: type`,
/// `export type Name = type`, or `command name(parameters): type` without a
/// body. A function declaration can have `requires` and `ensures` clauses
/// on following lines, as in the module that it declares. A type can use
/// the aliases that the file declares.
pub fn declarations(source: &str) -> Result<Vec<(usize, Export)>, Vec<usize>> {
    declaration_contracts(source).map(|declared| {
        declared
            .into_iter()
            .map(|(line, export, _clauses)| (line, export))
            .collect()
    })
}

/// A declaration of a declaration file, with its line number and the
/// `requires` and `ensures` clauses after it.
pub type DeclaredExport = (usize, Export, Vec<Clause>);

/// Returns each declaration of a declaration file with its clauses.
///
/// Each entry has the line number of the declaration, the export, and the
/// `requires` and `ensures` clauses after a function declaration. The
/// error is the number of each line that is not a declaration or a clause
/// of one.
///
/// A clause line belongs to the function declaration before it. A
/// declaration of a value, an alias, or a command has no clauses.
pub fn declaration_contracts(source: &str) -> Result<Vec<DeclaredExport>, Vec<usize>> {
    let declared_aliases = declared_aliases(source);
    let clauses_at: BTreeMap<usize, Vec<Clause>> = contract::contracts(source)
        .into_iter()
        .map(|contract| (contract.line, contract.clauses))
        .collect();
    let mut declared = Vec::new();
    let mut errors = Vec::new();
    let clause_lines: Vec<usize> = clauses_at
        .values()
        .flatten()
        .map(|clause| clause.line)
        .collect();
    for (text, line) in source.lines().zip(1..) {
        let text = text.trim();
        if text.is_empty()
            || text.starts_with('#')
            || clause_lines.contains(&line)
            || command_line(text, &declared_aliases).is_some()
        {
            continue;
        }
        let export = declaration_line(text)
            .filter(|(_export, names)| names.iter().all(|name| declared_aliases.contains(name)));
        match export {
            Some((export, _names)) => {
                let clauses = clauses_at.get(&line).cloned().unwrap_or_default();
                declared.push((line, export, clauses));
            }
            None => errors.push(line),
        }
    }
    if errors.is_empty() {
        Ok(declared)
    } else {
        Err(errors)
    }
}

/// Returns the names of the aliases that a declaration file declares with
/// `export type`.
fn declared_aliases(source: &str) -> Vec<String> {
    crate::type_alias::aliases(source)
        .into_iter()
        .filter(|alias| alias.exported)
        .map(|alias| alias.name)
        .collect()
}

/// Parses one declaration, and returns it with the alias names of its
/// types. A declaration has no body and no value.
fn declaration_line(text: &str) -> Option<(Export, Vec<String>)> {
    let form = text.strip_prefix("export ")?;
    if let Some(alias) = type_alias::parse(form) {
        let names = alias_names(alias.type_text())?;
        return Some((Export::alias(alias.name(), alias.type_text()), names));
    }
    if form.starts_with("function ") {
        let signature = signature::parse_head(form)?;
        let function = signature.typed_function();
        let mut names = Vec::new();
        for type_text in function.parameter_types.iter().map(String::as_str) {
            names.extend(alias_names(type_text.trim_start_matches("..."))?);
        }
        names.extend(alias_names(signature.return_type()).unwrap_or_default());
        return Some((Export::function(function), names));
    }
    let (keyword, rest) = form.split_once(' ')?;
    if keyword != "const" && keyword != "var" {
        return None;
    }
    let (name, type_text) = rest.split_once(':')?;
    let names = alias_names(type_text)?;
    identifier(name.trim()).map(|name| (Export::value(name), names))
}

/// Returns the alias names of the text of a type, or `None` if the text is
/// not a type.
fn alias_names(type_text: &str) -> Option<Vec<String>> {
    let parsed = types::parse(type_text).ok()?;
    Some(
        parsed
            .alias_names()
            .into_iter()
            .map(str::to_owned)
            .collect(),
    )
}

/// Returns each command that a declaration file declares, with its line
/// number. Each other line does not count.
pub fn commands(source: &str) -> Vec<(usize, CommandDeclaration)> {
    let declared_aliases = declared_aliases(source);
    source
        .lines()
        .zip(1..)
        .filter_map(|(text, line)| Some((line, command_line(text.trim(), &declared_aliases)?)))
        .collect()
}

/// Parses `command name(parameters): type`. The command has no body, and
/// the return type is optional. Each alias name in a type must be one of the
/// declared aliases.
fn command_line(text: &str, declared_aliases: &[String]) -> Option<CommandDeclaration> {
    let form = text.strip_prefix("command ")?;
    if form.contains('{') || !form.contains('(') {
        return None;
    }
    let head = format!("function {}", form.trim());
    let signature = signature::parse_head(&head)?;
    let return_type = signature.return_type().trim();
    let function = signature.typed_function();
    let mut names = Vec::new();
    for type_text in function.parameter_types.iter().map(String::as_str) {
        names.extend(alias_names(type_text.trim_start_matches("..."))?);
    }
    if !return_type.is_empty() {
        names.extend(alias_names(return_type)?);
    }
    if !names.iter().all(|name| declared_aliases.contains(name)) {
        return None;
    }
    Some(CommandDeclaration {
        function,
        return_type: return_type.to_owned(),
    })
}
