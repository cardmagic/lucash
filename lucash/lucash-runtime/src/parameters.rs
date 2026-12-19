//! The `__lucash_parameters` builtin: it attaches the type of each typed
//! parameter to its local variable, so an expression reads the parameter
//! with its type. A value that does not have its type keeps no type, and
//! the builtin never fails: `__lucash_check_argument` reports a bad
//! argument.

use brush_core::{
    ExecutionContext, ExecutionResult, ShellExtensions,
    builtins::{Builtin, ContentOptions, ContentType, Invocation, ParseArgs, UsageError},
};

use crate::typed_value;

/// Attaches the type of each parameter in `NAME:TYPE` words.
pub struct Parameters {
    tags: Vec<String>,
}

impl ParseArgs for Parameters {
    fn content(
        name: &str,
        _content_type: ContentType,
        _options: &ContentOptions,
    ) -> Result<String, brush_core::Error> {
        Ok(format!(
            "{name}: attaches the types of the parameters of a lucash function"
        ))
    }

    fn parse(invocation: Invocation<'_>) -> Result<Self, UsageError> {
        let tags = invocation.args().iter().map(ToString::to_string).collect();
        Ok(Self { tags })
    }
}

impl<SE: ShellExtensions> Builtin<SE> for Parameters {
    type Error = brush_core::Error;

    fn execute(
        self,
        context: ExecutionContext<'_, SE>,
    ) -> impl Future<Output = Result<ExecutionResult, Self::Error>> + Send {
        for tag in self.tags {
            let Some((name, _type_text)) = tag.split_once(':') else {
                continue;
            };
            let Some((_scope, variable)) = context.shell.env_mut().get_mut(name) else {
                continue;
            };
            if typed_value::check(&tag, variable.value()).is_ok() {
                variable.set_lucash_type(Some(tag.clone()));
            }
        }
        std::future::ready(Ok(ExecutionResult::new(0)))
    }
}
