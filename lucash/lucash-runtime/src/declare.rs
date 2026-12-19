//! The `__lucash_declare` builtin.

use std::io::Write as _;

use brush_core::{
    ExecutionContext, ExecutionControlFlow, ExecutionResult, ShellExtensions, ShellVariable,
    builtins::{Builtin, ContentOptions, ContentType, Invocation, ParseArgs, UsageError},
    env::EnvironmentScope,
};

use crate::evaluate::evaluate;

const USAGE: &str = "usage: __lucash_declare KIND NAME TYPE EXPRESSION FILE LINE";

/// Declares a variable from a `const` or `var` declaration.
pub struct Declare {
    kind: String,
    name: String,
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
        let [kind, name, _type_text, expression, file, line] =
            <[String; 6]>::try_from(words).map_err(|_words| UsageError::new(USAGE))?;
        Ok(Self {
            kind,
            name,
            expression,
            file,
            line,
        })
    }
}

impl<SE: ShellExtensions> Builtin<SE> for Declare {
    type Error = brush_core::Error;

    fn execute(
        self,
        mut context: ExecutionContext<'_, SE>,
    ) -> impl Future<Output = Result<ExecutionResult, Self::Error>> + Send {
        std::future::ready(self.declare(&mut context))
    }
}

impl Declare {
    fn declare<SE: ShellExtensions>(
        &self,
        context: &mut ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, brush_core::Error> {
        let expression = match lucash_syntax::expression::parse(&self.expression) {
            Ok(expression) => expression,
            Err(error) => {
                let message = format!("{}:{}: error: {error}", self.file, self.line);
                return fail(context, &message);
            }
        };
        let mut variable = ShellVariable::new(evaluate(&expression).to_shell_value());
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

fn fail<SE: ShellExtensions>(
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
