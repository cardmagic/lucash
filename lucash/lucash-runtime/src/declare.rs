//! The `__lucash_declare` builtin.

use std::io::Write as _;

use brush_core::{
    ExecutionContext, ExecutionControlFlow, ExecutionResult, ShellExtensions, ShellVariable,
    builtins::{Builtin, ContentOptions, ContentType, Invocation, ParseArgs, UsageError},
    env::EnvironmentScope,
};

use crate::{
    evaluate::evaluate, shell_names::ShellNames, substitutions::CommandNames, type_check::accepts,
    value::Value,
};

const USAGE: &str = "usage: __lucash_declare KIND NAME TYPE EXPRESSION FILE LINE";

/// Declares a variable from a `const` or `var` declaration.
pub struct Declare {
    kind: String,
    name: String,
    type_text: String,
    expression: String,
    file: String,
    line: String,
}

impl ParseArgs for Declare {
    fn content(
        name: &str,
        _content_type: ContentType,
        _options: &ContentOptions,
    ) -> Result<String, brush_core::Error> {
        Ok(format!("{name}: declares a lucash const or var"))
    }

    fn parse(invocation: Invocation<'_>) -> Result<Self, UsageError> {
        let words: Vec<String> = invocation.args().iter().map(ToString::to_string).collect();
        let [kind, name, type_text, expression, file, line] =
            <[String; 6]>::try_from(words).map_err(|_words| UsageError::new(USAGE))?;
        Ok(Self {
            kind,
            name,
            type_text,
            expression,
            file,
            line,
        })
    }
}

impl<SE: ShellExtensions> Builtin<SE> for Declare {
    type Error = brush_core::Error;

    async fn execute(
        self,
        mut context: ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, Self::Error> {
        let outputs = self.command_outputs(&mut context).await?;
        self.declare(&mut context, outputs)
    }
}

impl Declare {
    /// Runs each command substitution of the value in a subshell, and
    /// returns each command with its output, without the last newlines.
    async fn command_outputs<SE: ShellExtensions>(
        &self,
        context: &mut ExecutionContext<'_, SE>,
    ) -> Result<Vec<(String, String)>, brush_core::Error> {
        let Ok(expression) = lucash_syntax::expression::parse(&self.expression) else {
            return Ok(Vec::new());
        };
        let mut outputs = Vec::new();
        for command in crate::substitutions::commands(&expression) {
            let output =
                brush_core::command_output(context.shell, &context.params, command.to_owned())
                    .await?;
            outputs.push((command.to_owned(), output.trim_end_matches('\n').to_owned()));
        }
        Ok(outputs)
    }

    fn declare<SE: ShellExtensions>(
        &self,
        context: &mut ExecutionContext<'_, SE>,
        outputs: Vec<(String, String)>,
    ) -> Result<ExecutionResult, brush_core::Error> {
        let checked = {
            let shell_names = ShellNames::new(context.shell);
            self.checked_value(&CommandNames::new(outputs, &shell_names))
        };
        match checked {
            Ok(value) => self.store(context, &value),
            Err(message) => {
                let message = format!("{}:{}: error: {message}", self.file, self.line);
                fail(context, &message)
            }
        }
    }

    fn checked_value(&self, names: &dyn crate::evaluate::Names) -> Result<Value, String> {
        let expression = lucash_syntax::expression::parse(&self.expression)
            .map_err(|error| error.to_string())?;
        let value = evaluate(&expression, names).map_err(|error| error.to_string())?;
        if self.type_text.is_empty() {
            return Ok(value);
        }
        let expected =
            lucash_syntax::types::parse(&self.type_text).map_err(|error| error.to_string())?;
        if accepts(&expected, &value) {
            return Ok(value);
        }
        Err(format!(
            "`{}` must be a {}, but the value is {}",
            self.name,
            self.type_text,
            value.kind()
        ))
    }

    fn store<SE: ShellExtensions>(
        &self,
        context: &mut ExecutionContext<'_, SE>,
        value: &Value,
    ) -> Result<ExecutionResult, brush_core::Error> {
        let shell_value = match value.to_shell_value() {
            Ok(shell_value) => shell_value,
            Err(message) => {
                let message = format!("{}:{}: error: {message}", self.file, self.line);
                return fail(context, &message);
            }
        };
        let mut variable = ShellVariable::new(shell_value);
        if !self.type_text.is_empty() {
            variable.set_lucash_type(Some(crate::typed_value::tag(&self.name, &self.type_text)));
        }
        if self.kind == "const" {
            variable.set_readonly();
        }
        let scope = if context.shell.in_function() {
            EnvironmentScope::Local
        } else {
            EnvironmentScope::Global
        };
        context
            .shell
            .env_mut()
            .add(self.name.clone(), variable, scope)?;
        Ok(ExecutionResult::new(0))
    }
}

/// Writes `message` to stderr and returns status 2. A script stops.
pub fn fail<SE: ShellExtensions>(
    context: &ExecutionContext<'_, SE>,
    message: &str,
) -> Result<ExecutionResult, brush_core::Error> {
    writeln!(context.stderr(), "{message}")?;
    let mut result = ExecutionResult::new(2);
    if !context.shell.options().interactive {
        result.next_control_flow = ExecutionControlFlow::ExitShell;
    }
    Ok(result)
}
