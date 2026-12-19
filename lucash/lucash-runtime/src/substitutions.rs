//! Command substitutions in the value of a `const` or `var`. The runtime runs
//! each command before it evaluates the value, the same way that bash runs
//! each `$( … )` of a word before the word gets its value.

use lucash_syntax::expression::{Expression, TemplatePart};

use crate::{evaluate::Names, value::Value};

/// Returns the text of each command substitution in an expression, in source
/// order.
pub fn commands(expression: &Expression) -> Vec<&str> {
    if let Expression::Template(parts) = expression {
        return parts
            .iter()
            .flat_map(|part| match part {
                TemplatePart::Command(command) => vec![command.as_str()],
                TemplatePart::Expression(inner) => commands(inner),
                TemplatePart::Text(_) | TemplatePart::Name(_) => Vec::new(),
            })
            .collect();
    }
    expression
        .children()
        .into_iter()
        .flat_map(commands)
        .collect()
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
