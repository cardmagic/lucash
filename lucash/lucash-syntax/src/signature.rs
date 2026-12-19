//! Typed function signatures: `function name(param: type, …): type {`.

/// A typed function signature that opens a function body on its line.
pub struct Signature<'source> {
    indent: &'source str,
    name: &'source str,
    parameters: Vec<Parameter<'source>>,
}

/// One typed parameter of a signature.
pub struct Parameter<'source> {
    name: &'source str,
    default: Option<&'source str>,
}

impl Parameter<'_> {
    fn to_binding(&self, position: usize) -> String {
        self.default.map_or_else(
            || format!("{}=\"${position}\"", self.name),
            |default| format!("{}=\"${{{position}-{default}}}\"", self.name),
        )
    }
}

impl Signature<'_> {
    /// Returns the bash line that opens the function and binds each parameter
    /// to a local variable.
    pub fn to_bash(&self) -> String {
        let bindings: Vec<String> = self
            .parameters
            .iter()
            .zip(1..)
            .map(|(parameter, position)| parameter.to_binding(position))
            .collect();
        format!(
            "{}function {} {{ local {};",
            self.indent,
            self.name,
            bindings.join(" ")
        )
    }
}

/// Parses a line that holds a typed signature. Returns `None` for any other
/// line, including a bash function with empty parentheses.
pub fn parse(line: &str) -> Option<Signature<'_>> {
    let text = line.trim_start();
    let indent = line.strip_suffix(text)?;
    let (name, rest) = text.strip_prefix("function ")?.split_once('(')?;
    let (parameter_list, rest) = rest.rsplit_once(')')?;
    let return_type = rest.trim().strip_suffix('{')?.trim_end();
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
    })
}

fn parse_parameter(text: &str) -> Option<Parameter<'_>> {
    let (name, annotation) = text.split_once(':')?;
    let default = annotation
        .split_once('=')
        .map(|(_type_name, default)| default.trim());
    Some(Parameter {
        name: identifier(name.trim())?,
        default,
    })
}

fn identifier(text: &str) -> Option<&str> {
    let mut characters = text.chars();
    let first = characters.next()?;
    let valid_start = first == '_' || first.is_ascii_alphabetic();
    let valid_rest =
        characters.all(|character| character == '_' || character.is_ascii_alphanumeric());
    (valid_start && valid_rest).then_some(text)
}
