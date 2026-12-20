//! The `__lucash_redeclare` builtin: it runs before a typed declaration
//! with a value, and removes the type of the variable that the declaration
//! assigns. Thus a declaration that runs again, for example in a loop,
//! gives the variable a new value of its type, and the old type does not
//! check the bash assignment first.

use brush_core::{
    ExecutionContext, ExecutionResult, Shell, ShellExtensions,
    builtins::{Builtin, ContentOptions, ContentType, Invocation, ParseArgs, UsageError},
    env::{EnvironmentLookup, EnvironmentScope},
};

const USAGE: &str = "usage: __lucash_redeclare KIND NAME";

/// Removes the type of the variable that a declaration assigns. Its exit
/// status is the status of the command before it, so that the value of the
/// declaration can read that status in `$?`.
pub struct Redeclare {
    kind: String,
    name: String,
}

impl ParseArgs for Redeclare {
    fn content(
        name: &str,
        _content_type: ContentType,
        _options: &ContentOptions,
    ) -> Result<String, brush_core::Error> {
        Ok(format!(
            "{name}: removes the lucash type of a variable before a declaration"
        ))
    }

    fn parse(invocation: Invocation<'_>) -> Result<Self, UsageError> {
        let words: Vec<String> = invocation.args().iter().map(ToString::to_string).collect();
        let [kind, name] =
            <[String; 2]>::try_from(words).map_err(|_words| UsageError::new(USAGE))?;
        Ok(Self { kind, name })
    }
}

impl<SE: ShellExtensions> Builtin<SE> for Redeclare {
    type Error = brush_core::Error;

    fn execute(
        self,
        context: ExecutionContext<'_, SE>,
    ) -> impl Future<Output = Result<ExecutionResult, Self::Error>> + Send {
        let lookup = self.lookup(context.shell);
        if let Some(variable) = context
            .shell
            .env_mut()
            .get_mut_using_policy(&self.name, lookup)
            .filter(|variable| !variable.is_readonly())
        {
            variable.set_lucash_type(None);
        }
        let status = context.shell.last_exit_status();
        std::future::ready(Ok(ExecutionResult::new(status)))
    }
}

impl Redeclare {
    /// Returns where the declaration finds the variable that it assigns, by
    /// the rules of bash: `local` in the function, `declare` and `typeset` in
    /// the function or else anywhere.
    fn lookup<SE: ShellExtensions>(&self, shell: &Shell<SE>) -> EnvironmentLookup {
        if self.kind == "local" || shell.in_function() {
            EnvironmentLookup::OnlyInCurrent(EnvironmentScope::Local)
        } else {
            EnvironmentLookup::Anywhere
        }
    }
}
