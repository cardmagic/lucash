//! The parameters of a typed signature, how each one gets its argument, and
//! the check of each argument.

use crate::{brackets, declaration::single_quoted, signature::identifier, types};

/// The only type that a rest parameter can have: each argument is text.
const REST_TYPE: &str = "string[]";

/// The location of a call, for the error of an argument check.
const CALLER: &str = "\"${BASH_SOURCE[1]:-$0}\" \"${BASH_LINENO[0]}\"";

/// One typed parameter of a signature.
pub struct Parameter<'source> {
    /// The name of the parameter.
    pub name: &'source str,
    /// The canonical text of the type.
    pub type_text: String,
    binding: Binding<'source>,
}

/// How a parameter gets its value from the arguments.
enum Binding<'source> {
    /// The argument at the position of the parameter.
    Required,
    /// The argument at the position, or empty text without it: `name?: T`.
    Optional,
    /// The argument at the position, or this text if the argument is missing.
    Default(&'source str),
    /// Each argument from the position to the end, as an array.
    Rest,
}

impl<'source> Parameter<'source> {
    /// Returns `true` for a rest parameter, which binds the remaining
    /// arguments.
    pub const fn is_rest(&self) -> bool {
        matches!(self.binding, Binding::Rest)
    }

    /// Returns the text of the default value, if the parameter has one.
    pub const fn default(&self) -> Option<&'source str> {
        match self.binding {
            Binding::Default(text) => Some(text),
            Binding::Required | Binding::Optional | Binding::Rest => None,
        }
    }

    /// Returns the assignment that binds the parameter in a `local` command.
    pub fn to_binding(&self, position: usize) -> String {
        match self.binding {
            Binding::Required => format!("{}=\"${position}\"", self.name),
            Binding::Optional => format!("{}=\"${{{position}-}}\"", self.name),
            Binding::Default(default) => {
                format!("{}=\"${{{position}-{default}}}\"", self.name)
            }
            Binding::Rest => format!("{}=(\"${{@:{position}}}\")", self.name),
        }
    }

    /// Returns the check of the argument, or `None` for a type that takes
    /// each text. An optional parameter gets the check only if the call
    /// gives its argument.
    pub fn to_check(&self, function: &str, position: usize) -> Option<String> {
        let takes_all = types::parse(&self.type_text).is_ok_and(|parsed| parsed.accepts_all_text());
        if takes_all || self.is_rest() {
            return None;
        }
        let guard = if matches!(self.binding, Binding::Optional) {
            format!(" (( $# < {position} )) ||")
        } else {
            String::new()
        };
        Some(format!(
            "{guard} __lucash_check_argument {function} {position} {} {} {CALLER} || return 2;",
            self.name,
            single_quoted(&self.type_text)
        ))
    }
}

/// Parses the text between the parentheses of a signature. A rest
/// parameter must be the last one.
pub fn parse_list(list: &str) -> Option<Vec<Parameter<'_>>> {
    if list.trim().is_empty() {
        return Some(Vec::new());
    }
    let parameters = brackets::split(list, ',')
        .into_iter()
        .map(parse_parameter)
        .collect::<Option<Vec<_>>>()?;
    let rest_before_end = parameters.iter().rev().skip(1).any(Parameter::is_rest);
    (!rest_before_end).then_some(parameters)
}

fn parse_parameter(text: &str) -> Option<Parameter<'_>> {
    let (head, annotation) = text.split_once(':')?;
    let head = head.trim();
    if let Some(rest_name) = head.strip_prefix("...") {
        let type_text = types::parse(annotation).ok()?.to_string();
        return (type_text == REST_TYPE).then_some(Parameter {
            name: identifier(rest_name)?,
            type_text,
            binding: Binding::Rest,
        });
    }
    let (declared, length) = types::parse_prefix(annotation).ok()?;
    let after = annotation.get(length..)?.trim();
    let optional_name = head.strip_suffix('?').map(str::trim_end);
    let binding = match (optional_name, after.strip_prefix('=')) {
        (None, None) if after.is_empty() => Binding::Required,
        (Some(_name), None) if after.is_empty() => Binding::Optional,
        (None, Some(default)) => Binding::Default(default.trim()),
        _other => return None,
    };
    Some(Parameter {
        name: identifier(optional_name.unwrap_or(head))?,
        type_text: declared.to_string(),
        binding,
    })
}
