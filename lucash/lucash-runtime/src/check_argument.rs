//! The `__lucash_check_argument` builtin.

use brush_core::{
    ExecutionContext, ExecutionResult, ShellExtensions, ShellValue, ShellVariable,
    builtins::{Builtin, ContentOptions, ContentType, Invocation, ParseArgs, UsageError},
};
use lucash_syntax::types::Type;

use crate::{
    conversion::{describe, from_shell, noun, shell_form},
    place::{Place, fail},
    type_alias,
    value::Value,
};

const USAGE: &str = "usage: __lucash_check_argument FUNCTION POSITION NAME TYPE FILE LINE";

/// Checks the argument of a typed parameter at a call, and converts the
/// parameter to its type (section 5.3). A `block` argument must name a
/// function, and it gets no conversion.
pub struct CheckArgument {
    function: String,
    position: String,
    name: String,
    type_text: String,
    file: String,
    line: String,
}

impl CheckArgument {
    /// Returns the error message for an argument that does not convert to
    /// its type. An empty argument at a `block` parameter is a call without
    /// a block.
    pub fn message(&self, expected: &Type, argument: &str) -> String {
        let is_block = *expected == Type::Block;
        if is_block && argument.is_empty() {
            return format!("`{}` needs a block: add `do … done`", self.function);
        }
        let reason = if is_block {
            format!("\"{argument}\" names no function")
        } else {
            describe(expected, &Value::Text(argument.to_owned()))
        };
        format!(
            "argument {} of `{}` must be {}, but {reason}",
            self.position,
            self.function,
            noun(expected)
        )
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
        let [function, position, name, type_text, file, line] =
            <[String; 6]>::try_from(words).map_err(|_words| UsageError::new(USAGE))?;
        Ok(Self {
            function,
            position,
            name,
            type_text,
            file,
            line,
        })
    }
}

impl<SE: ShellExtensions> Builtin<SE> for CheckArgument {
    type Error = brush_core::Error;

    fn execute(
        self,
        mut context: ExecutionContext<'_, SE>,
    ) -> impl Future<Output = Result<ExecutionResult, Self::Error>> + Send {
        std::future::ready(self.check(&mut context))
    }
}

impl CheckArgument {
    fn check<SE: ShellExtensions>(
        &self,
        context: &mut ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, brush_core::Error> {
        let place = Place {
            file: &self.file,
            line: &self.line,
        };
        let expected = match type_alias::resolve(context.shell, &self.type_text) {
            Ok(expected) => expected,
            Err(message) => return fail(context, &place, &message),
        };
        let Some((scope, variable)) = context.shell.env().get(&self.name) else {
            return Ok(ExecutionResult::new(0));
        };
        let argument = Value::from_shell_value(variable.value()).unwrap_or(Value::Null);
        if expected == Type::Block {
            return self.check_block(context, &place, &argument.word_text());
        }
        let Some(converted) = from_shell(&expected, &argument) else {
            let message = self.message(&expected, &argument.word_text());
            return fail(context, &place, &message);
        };
        if let Some(form) = shell_form(&argument, &converted) {
            let parameter = ShellVariable::new(form);
            context
                .shell
                .env_mut()
                .add(self.name.clone(), parameter, scope)?;
        }
        if let Some((_scope, parameter)) = context.shell.env_mut().get_mut(&self.name) {
            let tag = crate::typed_value::tag(&self.name, &expected.to_string());
            parameter.set_lucash_type(Some(tag));
        }
        Ok(ExecutionResult::new(0))
    }

    /// Checks a block argument: it names a function that a call in the
    /// current file runs.
    /// Checks a `block` argument. A name that an import of the calling file
    /// binds becomes the name of the function that it calls, so that the
    /// callee can run it from its own module.
    fn check_block<SE: ShellExtensions>(
        &self,
        context: &mut ExecutionContext<'_, SE>,
        place: &Place<'_>,
        argument: &str,
    ) -> Result<ExecutionResult, brush_core::Error> {
        let imported = crate::modules::resolve_in(context.shell, &self.file, argument)
            .filter(|function| context.shell.funcs().get(function).is_some());
        if let Some(function) = imported {
            return self.bind_function(context, function);
        }
        if crate::modules::names_function(context.shell, argument) {
            return Ok(ExecutionResult::new(0));
        }
        fail(context, place, &self.message(&Type::Block, argument))
    }

    fn bind_function<SE: ShellExtensions>(
        &self,
        context: &mut ExecutionContext<'_, SE>,
        function: String,
    ) -> Result<ExecutionResult, brush_core::Error> {
        let Some((scope, _variable)) = context.shell.env().get(&self.name) else {
            return Ok(ExecutionResult::new(0));
        };
        let parameter = ShellVariable::new(ShellValue::String(function));
        context
            .shell
            .env_mut()
            .add(self.name.clone(), parameter, scope)?;
        Ok(ExecutionResult::new(0))
    }
}
