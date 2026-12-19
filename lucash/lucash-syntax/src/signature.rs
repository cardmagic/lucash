//! Typed function signatures: `function name(param: type, …): type {`.

/// The only type that a rest parameter can have: each argument is text.
const REST_TYPE: &str = "string[]";

/// The words that start a contract clause. A clause has its own line, so a
/// return type with one of these words is not a return type.
const CLAUSE_WORDS: [&str; 2] = ["requires", "ensures"];

/// A typed function signature that opens a function body on its line.
pub struct Signature<'source> {
    indent: &'source str,
    name: &'source str,
    parameters: Vec<Parameter<'source>>,
    body: &'source str,
}

/// One typed parameter of a signature.
pub struct Parameter<'source> {
    name: &'source str,
    type_name: &'source str,
    binding: Binding<'source>,
}

/// How a parameter gets its value from the arguments.
enum Binding<'source> {
    /// The argument at the position of the parameter.
    Required,
    /// The argument at the position, or this text if the argument is missing.
    Default(&'source str),
    /// Each argument from the position to the end, as an array.
    Rest,
}

impl Parameter<'_> {
    const fn is_rest(&self) -> bool {
        matches!(self.binding, Binding::Rest)
    }

    fn to_binding(&self, position: usize) -> String {
        match self.binding {
            Binding::Required => format!("{}=\"${position}\"", self.name),
            Binding::Default(default) => {
                format!("{}=\"${{{position}-{default}}}\"", self.name)
            }
            Binding::Rest => format!("{}=(\"${{@:{position}}}\")", self.name),
        }
    }

    fn to_check(&self, function: &str, position: usize) -> Option<String> {
        (self.type_name == "number").then(|| {
            format!(
                " __lucash_check_argument {function} {position} number \"${}\" \
                 \"${{BASH_SOURCE[1]:-$0}}\" \"${{BASH_LINENO[0]}}\" || return 2;",
                self.name
            )
        })
    }
}

impl Signature<'_> {
    /// Returns the name of the function.
    pub const fn name(&self) -> &str {
        self.name
    }

    /// Returns the name and the parameter types of the function.
    pub fn typed_function(&self) -> crate::TypedFunction {
        crate::TypedFunction {
            name: self.name.to_owned(),
            parameter_types: self
                .parameters
                .iter()
                .map(|parameter| parameter.type_name.to_owned())
                .collect(),
        }
    }

    /// Returns the bash line that opens the function and binds each parameter
    /// to a local variable.
    pub fn to_bash(&self) -> String {
        if self.parameters.is_empty() {
            return format!("{}function {} {{{}", self.indent, self.name, self.body);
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
        format!(
            "{}function {} {{ local {};{checks}{}",
            self.indent,
            self.name,
            bindings.join(" "),
            self.body
        )
    }
}

/// Parses a line that holds a typed signature. Returns `None` for any other
/// line, including a bash function with empty parentheses. A signature
/// without parameters needs a return type, because `function name() {` is a
/// bash function.
pub fn parse(line: &str) -> Option<Signature<'_>> {
    let text = line.trim_start();
    let indent = line.strip_suffix(text)?;
    let (name, rest) = text.strip_prefix("function ")?.split_once('(')?;
    let (parameter_list, rest) = rest.split_once(')')?;
    let (return_type, body) = rest.split_once('{')?;
    let return_type = return_type.trim();
    if !return_type.is_empty() && !return_type.starts_with(':') {
        return None;
    }
    if return_type
        .split_whitespace()
        .any(|word| CLAUSE_WORDS.contains(&word))
    {
        return None;
    }
    Some(Signature {
        indent,
        name: function_name(name.trim())?,
        parameters: parameters(parameter_list, return_type)?,
        body,
    })
}

fn parameters<'source>(list: &'source str, return_type: &str) -> Option<Vec<Parameter<'source>>> {
    if list.trim().is_empty() {
        return (!return_type.is_empty()).then(Vec::new);
    }
    let parameters = list
        .split(',')
        .map(parse_parameter)
        .collect::<Option<Vec<_>>>()?;
    let rest_before_end = parameters.iter().rev().skip(1).any(Parameter::is_rest);
    (!rest_before_end).then_some(parameters)
}

fn parse_parameter(text: &str) -> Option<Parameter<'_>> {
    let (name, annotation) = text.split_once(':')?;
    if let Some(rest_name) = name.trim().strip_prefix("...") {
        let type_name = annotation.trim();
        return (type_name == REST_TYPE).then_some(Parameter {
            name: identifier(rest_name)?,
            type_name,
            binding: Binding::Rest,
        });
    }
    let (type_name, binding) = annotation
        .split_once('=')
        .map_or((annotation, Binding::Required), |(type_name, default)| {
            (type_name, Binding::Default(default.trim()))
        });
    Some(Parameter {
        name: identifier(name.trim())?,
        type_name: type_name.trim(),
        binding,
    })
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
