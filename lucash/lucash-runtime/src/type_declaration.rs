//! The `__lucash_type` builtin: it attaches a type to a variable that
//! `local`, `declare`, `typeset`, or `readonly` declared on the same line.

use brush_core::{
    ExecutionContext, ExecutionResult, ShellExtensions,
    builtins::{Builtin, ContentOptions, ContentType, Invocation, ParseArgs, UsageError},
};

use crate::{
    place::{Place, fail},
    typed_value,
};

const USAGE: &str = "usage: __lucash_type KIND NAME TYPE FILE LINE";

/// Attaches a type to a variable and checks its value.
pub struct TypeDeclaration {
    kind: String,
    name: String,
    type_text: String,
    file: String,
    line: String,
}

impl ParseArgs for TypeDeclaration {
    fn content(
        name: &str,
        _content_type: ContentType,
        _options: &ContentOptions,
    ) -> Result<String, brush_core::Error> {
        Ok(format!("{name}: attaches a lucash type to a variable"))
    }

    fn parse(invocation: Invocation<'_>) -> Result<Self, UsageError> {
        let words: Vec<String> = invocation.args().iter().map(ToString::to_string).collect();
        let [kind, name, type_text, file, line] =
            <[String; 5]>::try_from(words).map_err(|_words| UsageError::new(USAGE))?;
        Ok(Self {
            kind,
            name,
            type_text,
            file,
            line,
        })
    }
}

impl<SE: ShellExtensions> Builtin<SE> for TypeDeclaration {
    type Error = brush_core::Error;

    fn execute(
        self,
        mut context: ExecutionContext<'_, SE>,
    ) -> impl Future<Output = Result<ExecutionResult, Self::Error>> + Send {
        std::future::ready(self.attach(&mut context))
    }
}

impl TypeDeclaration {
    fn attach<SE: ShellExtensions>(
        &self,
        context: &mut ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, brush_core::Error> {
        let tag = typed_value::tag(&self.name, &self.type_text);
        let Some((_scope, variable)) = context.shell.env_mut().get_mut(&self.name) else {
            return Ok(ExecutionResult::new(0));
        };
        match typed_value::check(&tag, variable.value()) {
            Ok(()) => {
                variable.set_lucash_type(Some(tag));
                Ok(ExecutionResult::new(0))
            }
            Err(message) => {
                if self.kind != "readonly" {
                    context.shell.env_mut().unset(&self.name)?;
                }
                let place = Place {
                    file: &self.file,
                    line: &self.line,
                };
                fail(context, &place, &message)
            }
        }
    }
}
