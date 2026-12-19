//! Typed function signatures: `function name(param: type, …): type {`.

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
    default: Option<&'source str>,
}

impl Parameter<'_> {
    fn to_binding(&self, position: usize) -> String {
        self.default.map_or_else(
            || format!("{}=\"${position}\"", self.name),
            |default| format!("{}=\"${{{position}-{default}}}\"", self.name),
        )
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

    /// Returns `true` if the function body also ends on this line.
    pub fn closes(&self) -> bool {
        self.body.trim_end().ends_with('}')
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
/// line, including a bash function with empty parentheses.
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
    let parameters = parameter_list
        .split(',')
        .map(parse_parameter)
        .collect::<Option<Vec<_>>>()?;
    Some(Signature {
        indent,
        name: identifier(name.trim())?,
        parameters,
        body,
    })
}

fn parse_parameter(text: &str) -> Option<Parameter<'_>> {
    let (name, annotation) = text.split_once(':')?;
    let (type_name, default) = annotation
        .split_once('=')
        .map_or((annotation, None), |(type_name, default)| {
            (type_name, Some(default.trim()))
        });
    Some(Parameter {
        name: identifier(name.trim())?,
        type_name: type_name.trim(),
        default,
    })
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
