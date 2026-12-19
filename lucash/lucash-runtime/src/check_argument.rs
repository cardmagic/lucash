//! The `__lucash_check_argument` builtin.

use std::io::Write as _;

use brush_core::{
    ExecutionContext, ExecutionControlFlow, ExecutionResult, ShellExtensions,
    builtins::{Builtin, ContentOptions, ContentType, Invocation, ParseArgs, UsageError},
};

use lucash_syntax::types::is_number;

const USAGE: &str = "usage: __lucash_check_argument FUNCTION POSITION TYPE VALUE FILE LINE";

/// Checks the argument of a typed parameter at a call.
pub struct CheckArgument {
    function: String,
    position: String,
    type_name: String,
    value: String,
    file: String,
    line: String,
}

impl CheckArgument {
    /// Returns the error message for an argument of the wrong type.
    pub fn message(&self) -> String {
        format!(
            "{}:{}: error: argument {} of `{}` must be a {}, but \"{}\" is not a {}",
            self.file,
            self.line,
            self.position,
            self.function,
            self.type_name,
            self.value,
            self.type_name
        )
    }

    fn accepts_value(&self) -> bool {
        self.type_name != "number" || is_number(&self.value)
    }
}

impl ParseArgs for CheckArgument {
    fn content(
        name: &str,
        _content_type: ContentType,
        _options: &ContentOptions,
    ) -> Result<String, brush_core::Error> {
        Ok(format!(
            "{name}: checks the argument of a typed lucash parameter"
        ))
    }

    fn parse(invocation: Invocation<'_>) -> Result<Self, UsageError> {
        let words: Vec<String> = invocation.args().iter().map(ToString::to_string).collect();
        let [function, position, type_name, value, file, line] =
            <[String; 6]>::try_from(words).map_err(|_words| UsageError::new(USAGE))?;
        Ok(Self {
            function,
            position,
            type_name,
            value,
            file,
            line,
        })
    }
}

impl<SE: ShellExtensions> Builtin<SE> for CheckArgument {
    type Error = brush_core::Error;

    fn execute(
        self,
        context: ExecutionContext<'_, SE>,
    ) -> impl Future<Output = Result<ExecutionResult, Self::Error>> + Send {
        std::future::ready(self.check(&context))
    }
}

impl CheckArgument {
    fn check<SE: ShellExtensions>(
        &self,
        context: &ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, brush_core::Error> {
        if self.accepts_value() {
            return Ok(ExecutionResult::new(0));
        }
        writeln!(context.stderr(), "{}", self.message())?;
        let mut result = ExecutionResult::new(2);
        if !context.shell.options().interactive {
            result.next_control_flow = ExecutionControlFlow::ExitShell;
        }
        Ok(result)
    }
}
