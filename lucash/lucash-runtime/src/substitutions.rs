//! Command substitutions in the value of a `const` or `var`. The runtime runs
//! each command before it evaluates the value, the same way that bash runs
//! each `$( … )` of a word before the word gets its value.

use lucash_syntax::expression::{Expression, TemplatePart};

use crate::{evaluate::Names, value::Value};

/// Returns the text of each command substitution in an expression, in source
/// order.
pub fn commands(expression: &Expression) -> Vec<&str> {
    match expression {
        Expression::Template(parts) => parts
            .iter()
            .filter_map(|part| match part {
                TemplatePart::Command(command) => Some(command.as_str()),
                TemplatePart::Text(_) | TemplatePart::Name(_) => None,
            })
            .collect(),
        Expression::Array(elements) => elements.iter().flat_map(commands).collect(),
        Expression::Record(entries) => entries
            .iter()
            .flat_map(|(_key, value)| commands(value))
            .collect(),
        Expression::Call {
            receiver,
            arguments,
            ..
        } => std::iter::once(&**receiver)
            .chain(arguments)
            .flat_map(commands)
            .collect(),
        Expression::Arrow { body, .. } | Expression::Not(body) | Expression::Negate(body) => {
            commands(body)
        }
        Expression::Binary { left, right, .. } => {
            let mut found = commands(left);
            found.extend(commands(right));
            found
        }
        Expression::Text(_)
        | Expression::Number(_)
        | Expression::Boolean(_)
        | Expression::Null
        | Expression::Name(_) => Vec::new(),
    }
}

/// Names that also know the output of each command that ran.
pub struct CommandNames<'outer> {
    outputs: Vec<(String, String)>,
    outer: &'outer dyn Names,
}

impl<'outer> CommandNames<'outer> {
    /// Puts the outputs of the commands in front of the outer names. Each
    /// output is a command and its output, without the last newlines.
    pub const fn new(outputs: Vec<(String, String)>, outer: &'outer dyn Names) -> Self {
        Self { outputs, outer }
    }
}

impl Names for CommandNames<'_> {
    fn value_of(&self, name: &str) -> Option<Value> {
        self.outer.value_of(name)
    }

    fn command_output(&self, command: &str) -> Option<String> {
        self.outputs
            .iter()
            .find(|(known, _output)| known == command)
            .map(|(_command, output)| output.clone())
    }
}
