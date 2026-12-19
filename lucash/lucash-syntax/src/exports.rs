//! The exports of a module, and the lines of a declaration file.

use crate::{
    TypedFunction, declaration, module,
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
    let heads = crate::contract_heads(source);
    source
        .lines()
        .zip(1..)
        .filter_map(|(line, number)| {
            let (_indent, form) = module::exported(line)?;
            if let Some(signature) = crate::signature_on(form, number, &heads) {
                return Some(Export::function(signature.typed_function()));
            }
            if let Some(alias) = type_alias::parse(form) {
                return Some(Export::alias(alias.name(), alias.type_text()));
            }
            declaration::parse(form).map(|declaration| Export::value(declaration.name()))
        })
        .collect()
}

/// Returns the exports that a declaration file declares, each with its line
/// number, or the number of each line that is not a declaration.
///
/// Each line is blank, a comment, `export function name(parameters): type`
/// without a body, `export const name: type`, `export var name: type`, or
/// `export type Name = type`. A type can use the aliases that the file
/// declares.
pub fn declarations(source: &str) -> Result<Vec<(usize, Export)>, Vec<usize>> {
    let declared_aliases: Vec<String> = crate::type_alias::aliases(source)
        .into_iter()
        .filter(|alias| alias.exported)
        .map(|alias| alias.name)
        .collect();
    let mut declared = Vec::new();
    let mut errors = Vec::new();
    for (text, line) in source.lines().zip(1..) {
        let text = text.trim();
        if text.is_empty() || text.starts_with('#') {
            continue;
        }
        let export = declaration_line(text)
            .filter(|(_export, names)| names.iter().all(|name| declared_aliases.contains(name)));
        match export {
            Some((export, _names)) => declared.push((line, export)),
            None => errors.push(line),
        }
    }
    if errors.is_empty() {
        Ok(declared)
    } else {
        Err(errors)
    }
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
