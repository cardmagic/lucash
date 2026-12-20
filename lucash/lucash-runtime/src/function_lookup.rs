//! The `__lucash_function` builtin: it prints the function that a call of a
//! name runs in a file. The standard library uses it to call a function
//! that the caller imported, for example in `run-commands` of `std:cli`.

use std::io::Write as _;

use brush_core::{
    ExecutionContext, ExecutionResult, Shell, ShellExtensions,
    builtins::{Builtin, ContentOptions, ContentType, Invocation, ParseArgs, UsageError},
};

const USAGE: &str = "usage: __lucash_function NAME FILE";

/// The prefix of a name that runs a function of the global scope from each
/// file, also from a module with a function of the same name.
pub const GLOBAL_PREFIX: &str = "__lucash_global::";

/// Returns a name that runs, from any file, the function that a call of
/// `name` in `file` runs: the function that `file` binds to the name, else
/// the global function. A name that `file` binds to a function that is
/// gone runs no function, as a call of it in `file` does. A global function that the current file hides with
/// its own function gets [`GLOBAL_PREFIX`]. Returns `None` if the call in
/// `file` runs no function.
pub fn function_in<SE: ShellExtensions>(
    shell: &Shell<SE>,
    file: &str,
    name: &str,
) -> Option<String> {
    if let Some(bound) = crate::modules::resolve_in(shell, file, name) {
        return shell.funcs().get(&bound).is_some().then_some(bound);
    }
    let global = name.strip_prefix(GLOBAL_PREFIX).unwrap_or(name);
    shell.funcs().get(global)?;
    let hidden = crate::modules::resolve(shell, global).is_some_and(|function| function != global);
    if hidden {
        return Some(format!("{GLOBAL_PREFIX}{global}"));
    }
    Some(global.to_owned())
}

/// Prints a name that runs the function that a call of NAME in FILE runs,
/// as [`function_in`] gives it. A name that runs no function gives status 1
/// and no output.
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
        let Some(function) = function_in(context.shell, &self.file, &self.name) else {
            return Ok(ExecutionResult::new(1));
        };
        writeln!(context.stdout(), "{function}")?;
        Ok(ExecutionResult::success())
    }
}
