//! The `__lucash_check_argument` builtin.

use brush_core::{
    ExecutionContext, ExecutionResult, Shell, ShellExtensions,
    builtins::{Builtin, ContentOptions, ContentType, Invocation, ParseArgs, UsageError},
};

use lucash_syntax::{BLOCK_TYPE, types::is_number};

use crate::place::{Place, fail};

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
        if self.type_name == BLOCK_TYPE && self.value.is_empty() {
            return format!("`{}` needs a block: add `do … done`", self.function);
        }
        let problem = if self.type_name == BLOCK_TYPE {
            format!("\"{}\" names no function", self.value)
        } else {
            format!("\"{}\" is not a {}", self.value, self.type_name)
        };
        format!(
            "argument {} of `{}` must be a {}, but {problem}",
            self.position, self.function, self.type_name
        )
    }

    /// Returns `true` if the argument has the type of the parameter. A
    /// block names a function that the callee can call.
    fn accepts<SE: ShellExtensions>(&self, shell: &Shell<SE>) -> bool {
        match self.type_name.as_str() {
            "number" => is_number(&self.value),
            BLOCK_TYPE => crate::modules::names_function(shell, &self.value),
            _ => true,
        }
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
        if self.accepts(context.shell) {
            return Ok(ExecutionResult::new(0));
        }
        let place = Place {
            file: &self.file,
            line: &self.line,
        };
        fail(context, &place, &self.message())
    }
}
