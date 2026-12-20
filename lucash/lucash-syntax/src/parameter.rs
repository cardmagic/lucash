//! One parameter of a typed function signature, and how it gets its
//! argument.

use crate::signature::identifier;

/// The only type that a rest parameter can have: each argument is text.
const REST_TYPE: &str = "string[]";

/// The type of a parameter that gets the name of a block function.
pub const BLOCK_TYPE: &str = "block";

/// The types that the runtime checks at each call.
const CHECKED_TYPES: [&str; 2] = ["number", BLOCK_TYPE];

/// One typed parameter of a signature.
pub struct Parameter<'source> {
    /// The name of the parameter.
    pub name: &'source str,
    /// The type of the parameter.
    pub type_name: &'source str,
    /// How the parameter gets its value.
    pub binding: Binding<'source>,
}

/// How a parameter gets its value from the arguments.
pub enum Binding<'source> {
    /// The argument at the position of the parameter.
    Required,
    /// The argument at the position, or this text if the argument is missing.
    Default(&'source str),
    /// Each argument from the position to the end, as an array.
    Rest,
    /// Each argument from the position up to the last one, as an array: a
    /// rest parameter before a block parameter.
    RestBeforeLast,
    /// The last argument: a block parameter after a rest parameter.
    Last,
}

impl Parameter<'_> {
    /// Returns `true` for a parameter that gets several arguments.
    pub const fn is_rest(&self) -> bool {
        matches!(self.binding, Binding::Rest | Binding::RestBeforeLast)
    }

    /// Returns the assignment that binds the parameter to its argument.
    pub fn to_binding(&self, position: usize) -> String {
        match self.binding {
            Binding::Required => format!("{}=\"${position}\"", self.name),
            Binding::Default(default) => {
                format!("{}=\"${{{position}-{default}}}\"", self.name)
            }
            Binding::Rest => format!("{}=(\"${{@:{position}}}\")", self.name),
            Binding::RestBeforeLast => format!(
                "{}=(\"${{@:{position}:$(( $# > {position} ? $# - {position} : 0 ))}}\")",
                self.name
            ),
            Binding::Last => format!("{}=\"${{@: -1}}\"", self.name),
        }
    }

    /// Returns the runtime check of the argument, for a checked type.
    pub fn to_check(&self, function: &str, position: usize) -> Option<String> {
        CHECKED_TYPES.contains(&self.type_name).then(|| {
            format!(
                " __lucash_check_argument {function} {position} {} \"${}\" \
                 \"${{BASH_SOURCE[1]:-$0}}\" \"${{BASH_LINENO[0]}}\" || return 2;",
                self.type_name, self.name
            )
        })
    }
}

/// Lets a block parameter follow a rest parameter: the translator passes a
/// block as the last argument, so the rest parameter gets each argument
/// before it.
pub fn bind_block_after_rest(parameters: &mut [Parameter<'_>]) {
    let [.., rest, last] = parameters else {
        return;
    };
    let rest_then_block = matches!(rest.binding, Binding::Rest)
        && matches!(last.binding, Binding::Required)
        && last.type_name == BLOCK_TYPE;
    if rest_then_block {
        rest.binding = Binding::RestBeforeLast;
        last.binding = Binding::Last;
    }
}

/// Parses one parameter: `name: type`, `name: type = default`, or
/// `...name: string[]`.
pub fn parse_parameter(text: &str) -> Option<Parameter<'_>> {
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
