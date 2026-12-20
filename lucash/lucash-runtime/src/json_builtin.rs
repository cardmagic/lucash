//! The `__lucash_json` builtin: the JSON text of a variable, for the
//! `${name@J}` operator.

use std::io::Write as _;

use brush_core::{
    ExecutionContext, ExecutionResult, ShellExtensions, ShellVariable,
    builtins::{Builtin, ContentOptions, ContentType, Invocation, ParseArgs, UsageError},
};

use crate::{contract::convert, json, value::Value};

const USAGE: &str = "usage: __lucash_json NAME";

/// Writes the JSON text of one variable.
pub struct Json {
    name: String,
}

impl ParseArgs for Json {
    fn content(
        name: &str,
        _content_type: ContentType,
        _options: &ContentOptions,
    ) -> Result<String, brush_core::Error> {
        Ok(format!("{name}: writes the JSON text of a variable"))
    }

    fn parse(invocation: Invocation<'_>) -> Result<Self, UsageError> {
        let words: Vec<String> = invocation.args().iter().map(ToString::to_string).collect();
        let [name] = <[String; 1]>::try_from(words).map_err(|_words| UsageError::new(USAGE))?;
        Ok(Self { name })
    }
}

impl<SE: ShellExtensions> Builtin<SE> for Json {
    type Error = brush_core::Error;

    fn execute(
        self,
        context: ExecutionContext<'_, SE>,
    ) -> impl Future<Output = Result<ExecutionResult, Self::Error>> + Send {
        std::future::ready(self.write(&context))
    }
}

impl Json {
    fn write<SE: ShellExtensions>(
        &self,
        context: &ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, brush_core::Error> {
        let text = context
            .shell
            .env()
            .get(&self.name)
            .and_then(|(_scope, variable)| typed_value(variable))
            .map_or_else(|| String::from("null"), |value| json::text(&value));
        writeln!(context.stdout(), "{text}")?;
        Ok(ExecutionResult::new(0))
    }
}

/// Returns the lucash value of a variable. The type tag of a declared
/// variable makes its text a number or a boolean where the type says so.
fn typed_value(variable: &ShellVariable) -> Option<Value> {
    let value = Value::from_shell_value(variable.value())?;
    let Some((_name, type_text)) = variable.lucash_type().and_then(|tag| tag.split_once(':'))
    else {
        return Some(value);
    };
    Some(convert(type_text, value))
}
