//! Typed function signatures: `function name(param: type, …): type {`.

use crate::{
    brackets,
    declaration::single_quoted,
    parameters::{self, Parameter},
    types,
};

/// One parameter of a typed function, as a signature lookup reports it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ParameterRecord {
    /// The name of the parameter.
    pub name: String,
    /// The canonical text of the type.
    pub type_text: String,
    /// How the parameter gets its argument: `required`, `default`,
    /// `optional`, `rest`, or `block`.
    pub kind: String,
    /// The text of the default value as the signature writes it, or empty
    /// text.
    pub default: String,
}

/// A typed function signature. It opens a function body on its line, or,
/// for the head of a contract, on a later line.
pub struct Signature<'source> {
    indent: &'source str,
    name: &'source str,
    parameters: Vec<Parameter<'source>>,
    return_type: String,
    body: &'source str,
}

impl Signature<'_> {
    /// Returns the name of the function.
    pub const fn name(&self) -> &str {
        self.name
    }

    /// Returns the name and the parameter types of the function. The type
    /// of a rest parameter starts with `...`.
    pub fn typed_function(&self) -> crate::TypedFunction {
        crate::TypedFunction {
            name: self.name.to_owned(),
            parameter_types: self
                .parameters
                .iter()
                .map(|parameter| {
                    if parameter.is_rest() {
                        format!("...{}", parameter.type_text)
                    } else {
                        parameter.type_text.clone()
                    }
                })
                .collect(),
            takes_empty: self
                .parameters
                .iter()
                .map(|parameter| matches!(parameter.kind(), "default" | "optional"))
                .collect(),
        }
    }

    /// Returns the canonical text of the return type, or empty text if the
    /// signature has none.
    pub fn return_type(&self) -> &str {
        &self.return_type
    }

    /// Returns each parameter as `name:type`, the form that the contract
    /// builtins read.
    pub fn parameter_words(&self) -> Vec<String> {
        self.parameters
            .iter()
            .map(|parameter| format!("{}:{}", parameter.name, parameter.type_text))
            .collect()
    }

    /// Returns each parameter as the runtime reports it in a signature
    /// lookup.
    pub fn parameter_records(&self) -> Vec<ParameterRecord> {
        self.parameters
            .iter()
            .map(|parameter| ParameterRecord {
                name: parameter.name.to_owned(),
                type_text: parameter.type_text.clone(),
                kind: parameter.kind().to_owned(),
                default: parameter.default().unwrap_or_default().to_owned(),
            })
            .collect()
    }

    /// Returns each parameter as a parameter of a contract.
    pub fn contract_parameters(&self) -> Vec<crate::contract::ContractParameter> {
        self.parameters
            .iter()
            .map(|parameter| crate::contract::ContractParameter {
                name: parameter.name.to_owned(),
                type_name: parameter.type_text.clone(),
                rest: parameter.is_rest(),
                default: parameter.default().map(str::to_owned),
            })
            .collect()
    }

    /// Returns the `__lucash_local` command that binds each parameter to its argument,
    /// then the check of each argument, or empty text for a function without
    /// parameters. The checks also convert each argument to its type, and
    /// attach the type, so an expression reads the parameter with its type.
    pub fn bindings(&self) -> String {
        if self.parameters.is_empty() {
            return String::new();
        }
        let bindings: Vec<String> = self
            .parameters
            .iter()
            .zip(1..)
            .map(|(parameter, position)| parameter.to_binding(position))
            .collect();
        let checks: String = self
            .parameters
            .iter()
            .zip(1..)
            .filter_map(|(parameter, position)| parameter.to_check(self.name, position))
            .collect();
        format!("__lucash_local {};{checks}", bindings.join(" "))
    }

    /// Returns the bash line that opens the function and binds each parameter
    /// to a local variable.
    pub fn to_bash(&self) -> String {
        let define = self.define_call();
        if self.parameters.is_empty() {
            return format!(
                "{}{define}; function {} {{{}",
                self.indent, self.name, self.body
            );
        }
        format!(
            "{}{define}; function {} {{ {}{}",
            self.indent,
            self.name,
            self.bindings(),
            self.body
        )
    }

    /// Returns the call that records the parameters of the function when its
    /// definition runs, in the file, the `eval`, or the prompt that defines
    /// it: the name, then the name, the type, the kind, and the default text
    /// of each parameter.
    fn define_call(&self) -> String {
        let mut call = format!("__lucash_signature_define {}", self.name);
        for record in self.parameter_records() {
            let fields = [
                record.name,
                single_quoted(&record.type_text),
                record.kind,
                single_quoted(&record.default),
            ];
            for field in fields {
                call.push(' ');
                call.push_str(&field);
            }
        }
        call
    }
}

/// Parses a line that holds a typed signature. Returns `None` for any other
/// line, including a bash function with empty parentheses. A signature
/// without parameters needs a return type, because `function name() {` is a
/// bash function.
pub fn parse(line: &str) -> Option<Signature<'_>> {
    let parts = Parts::of(line)?;
    let (return_type, after) = return_type_of(parts.rest)?;
    let body = after.strip_prefix('{')?;
    parts.signature(return_type, body)
}

/// Parses a line that holds a typed signature without its `{`: the head of
/// a function whose body opens on a later line.
pub fn parse_head(line: &str) -> Option<Signature<'_>> {
    let parts = Parts::of(line)?;
    let (return_type, after) = return_type_of(parts.rest)?;
    after.is_empty().then_some(())?;
    parts.signature(return_type, "")
}

/// The text of a signature line, split at its parentheses.
struct Parts<'source> {
    indent: &'source str,
    name: &'source str,
    parameter_list: &'source str,
    rest: &'source str,
}

impl<'source> Parts<'source> {
    fn of(line: &'source str) -> Option<Self> {
        let text = line.trim_start();
        let indent = line.strip_suffix(text)?;
        let (name, rest) = text.strip_prefix("function ")?.split_once('(')?;
        let end = brackets::closing(rest)?;
        Some(Self {
            indent,
            name,
            parameter_list: rest.get(..end)?,
            rest: rest.get(end + 1..)?,
        })
    }

    fn signature(&self, return_type: String, body: &'source str) -> Option<Signature<'source>> {
        let parameters = parameters::parse_list(self.parameter_list)?;
        if parameters.is_empty() && return_type.is_empty() {
            return None;
        }
        Some(Signature {
            indent: self.indent,
            name: function_name(self.name.trim())?,
            parameters,
            return_type,
            body,
        })
    }
}

/// Splits the text after `)` into the canonical text of the return type and
/// the text after the type. The return type is empty text without a `:`.
/// Returns `None` if the text after `:` is not a type.
fn return_type_of(text: &str) -> Option<(String, &str)> {
    let text = text.trim_start();
    let Some(annotation) = text.strip_prefix(':') else {
        return Some((String::new(), text.trim_end()));
    };
    let (declared, length) = types::parse_prefix(annotation).ok()?;
    let after = annotation.get(length..)?.trim();
    Some((declared.to_string(), after))
}

/// Returns the text if it is a valid name for a typed function: a bash
/// variable name that can also have a hyphen after its first character.
pub fn function_name(text: &str) -> Option<&str> {
    if text.starts_with('-') {
        return None;
    }
    identifier(&text.replace('-', "_")).map(|_name| text)
}

/// Returns the text if it is a valid bash variable name.
pub fn identifier(text: &str) -> Option<&str> {
    let mut characters = text.chars();
    let first = characters.next()?;
    let valid_start = first == '_' || first.is_ascii_alphabetic();
    let valid_rest =
        characters.all(|character| character == '_' || character.is_ascii_alphanumeric());
    (valid_start && valid_rest).then_some(text)
}
