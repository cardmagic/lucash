//! The `__lucash_function` builtin: it prints the function that a call of a
//! name runs in a file. The standard library uses it to call a function
//! that the caller imported, for example in `run-commands` of `std:cli`.

use std::io::Write as _;

use brush_core::{
    ExecutionContext, ExecutionResult, ShellExtensions,
    builtins::{Builtin, ContentOptions, ContentType, Invocation, ParseArgs, UsageError},
};

const USAGE: &str = "usage: __lucash_function NAME FILE";

/// Prints the function that a call of NAME in FILE runs: the function that
/// an import of FILE binds to NAME, else NAME itself. A name that runs no
/// function gives status 1 and no output.
pub struct FunctionLookup {
    name: String,
    file: String,
}

impl ParseArgs for FunctionLookup {
    fn content(
        name: &str,
        _content_type: ContentType,
        _options: &ContentOptions,
    ) -> Result<String, brush_core::Error> {
        Ok(format!(
            "{name}: prints the function that a call of a name runs in a file"
        ))
    }

    fn parse(invocation: Invocation<'_>) -> Result<Self, UsageError> {
        let words: Vec<String> = invocation.args().iter().map(ToString::to_string).collect();
        let [name, file] =
            <[String; 2]>::try_from(words).map_err(|_words| UsageError::new(USAGE))?;
        Ok(Self { name, file })
    }
}

impl<SE: ShellExtensions> Builtin<SE> for FunctionLookup {
    type Error = brush_core::Error;

    fn execute(
        self,
        context: ExecutionContext<'_, SE>,
    ) -> impl Future<Output = Result<ExecutionResult, Self::Error>> + Send {
        std::future::ready(self.lookup(&context))
    }
}

impl FunctionLookup {
    fn lookup<SE: ShellExtensions>(
        &self,
        context: &ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, brush_core::Error> {
        let function = crate::modules::resolve_in(context.shell, &self.file, &self.name)
            .unwrap_or_else(|| self.name.clone());
        if self.name.is_empty() || context.shell.funcs().get(&function).is_none() {
            return Ok(ExecutionResult::new(1));
        }
        writeln!(context.stdout(), "{function}")?;
        Ok(ExecutionResult::success())
    }
}
