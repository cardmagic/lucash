//! The text of a string with variables and commands in it.

use lucash_syntax::expression::TemplatePart;

use crate::evaluate::{EvaluationError, Names, evaluate};

/// Returns the text of a template: each name gives the text of its value, as
/// `$name` does in bash. A name that is not set gives empty text. An
/// expression in braces gives the text of its value. A command substitution
/// gives the output of its command, which runs only in the value of a
/// `const` or `var`.
pub fn expand(parts: &[TemplatePart], names: &dyn Names) -> Result<String, EvaluationError> {
    parts
        .iter()
        .map(|part| match part {
            TemplatePart::Text(text) => Ok(text.clone()),
            TemplatePart::Name(name) => Ok(names
                .value_of(name)
                .map_or_else(String::new, |value| value.word_text())),
            TemplatePart::Expression(expression) => {
                evaluate(expression, names).map(|value| value.template_text())
            }
            TemplatePart::Command(command) => names.command_output(command).ok_or_else(|| {
                EvaluationError::new(format!(
                    "`$({command})` can run only in the value of a const or var"
                ))
            }),
        })
        .collect()
}
