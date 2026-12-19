//! The `__lucash_condition` builtin: it evaluates the condition of an `if`,
//! an `else if`, or a `while`.

use brush_core::{
    ExecutionContext, ExecutionResult, ShellExtensions,
    builtins::{Builtin, ContentOptions, ContentType, Invocation, ParseArgs, UsageError},
};

use crate::{
    evaluate::{Names, evaluate},
    place::{Place, fail},
    shell_names::ShellNames,
    value::Value,
};

const USAGE: &str = "usage: __lucash_condition EXPRESSION FILE LINE";

/// Evaluates a condition. Its status is 0 for `true` and 1 for `false`.
pub struct Condition {
    expression: String,
    file: String,
    line: String,
}

impl ParseArgs for Condition {
    fn content(
        name: &str,
        _content_type: ContentType,
        _options: &ContentOptions,
    ) -> Result<String, brush_core::Error> {
        Ok(format!("{name}: evaluates a lucash condition"))
    }

    fn parse(invocation: Invocation<'_>) -> Result<Self, UsageError> {
        let words: Vec<String> = invocation.args().iter().map(ToString::to_string).collect();
        let [expression, file, line] =
            <[String; 3]>::try_from(words).map_err(|_words| UsageError::new(USAGE))?;
        Ok(Self {
            expression,
            file,
            line,
        })
    }
}

impl<SE: ShellExtensions> Builtin<SE> for Condition {
    type Error = brush_core::Error;

    fn execute(
        self,
        context: ExecutionContext<'_, SE>,
    ) -> impl Future<Output = Result<ExecutionResult, Self::Error>> + Send {
        std::future::ready(self.check(&context))
    }
}

impl Condition {
    fn check<SE: ShellExtensions>(
        &self,
        context: &ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, brush_core::Error> {
        let value = self.value(&ShellNames::new(context.shell));
        match value {
            Ok(true) => Ok(ExecutionResult::new(0)),
            Ok(false) => Ok(ExecutionResult::new(1)),
            Err(message) => {
                let place = Place {
                    file: &self.file,
                    line: &self.line,
                };
                fail(context, &place, &message)
            }
        }
    }

    /// Returns the value of the condition, or the error message. The value
    /// must be a boolean. Lucash does not change other values into a
    /// boolean.
    pub fn value(&self, names: &dyn Names) -> Result<bool, String> {
        let text = &self.expression;
        let expression = lucash_syntax::expression::parse(text)
            .map_err(|error| format!("cannot read the condition `{text}`: {error}"))?;
        let value = evaluate(&expression, names)
            .map_err(|error| format!("cannot check the condition `{text}`: {error}"))?;
        match value {
            Value::Boolean(flag) => Ok(flag),
            Value::Text(_)
            | Value::Number(_)
            | Value::Null
            | Value::Array(_)
            | Value::Record(_) => Err(format!(
                "the condition `{text}` gives {}, not a boolean",
                value.kind()
            )),
        }
    }
}
