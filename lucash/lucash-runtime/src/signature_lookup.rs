//! The `__lucash_signature` builtin: it prints the parameters of a typed
//! function as JSON, so that the standard library can read a signature. For
//! example, `std:cli` maps the options of a command line to the parameters
//! of a function.

use std::io::Write as _;

use brush_core::{
    ExecutionContext, ExecutionResult, ShellExtensions,
    builtins::{Builtin, ContentOptions, ContentType, Invocation, ParseArgs, UsageError},
};
use lucash_syntax::session::{self, ParameterRecord};

use crate::{json, value::Value};

const USAGE: &str = "usage: __lucash_signature NAME";

/// Prints `{"file": …, "parameters": […]}` for the typed function that a
/// call of NAME runs. The file is the file that defines the function, for
/// the aliases of its types. A name without a typed signature gives status
/// 1.
pub struct SignatureLookup {
    name: String,
}

impl ParseArgs for SignatureLookup {
    fn content(
        name: &str,
        _content_type: ContentType,
        _options: &ContentOptions,
    ) -> Result<String, brush_core::Error> {
        Ok(format!(
            "{name}: prints the parameters of a typed lucash function"
        ))
    }

    fn parse(invocation: Invocation<'_>) -> Result<Self, UsageError> {
        let words: Vec<String> = invocation.args().iter().map(ToString::to_string).collect();
        let [name] = <[String; 1]>::try_from(words).map_err(|_words| UsageError::new(USAGE))?;
        Ok(Self { name })
    }
}

impl<SE: ShellExtensions> Builtin<SE> for SignatureLookup {
    type Error = brush_core::Error;

    fn execute(
        self,
        context: ExecutionContext<'_, SE>,
    ) -> impl Future<Output = Result<ExecutionResult, Self::Error>> + Send {
        std::future::ready(self.lookup(&context))
    }
}

impl SignatureLookup {
    fn lookup<SE: ShellExtensions>(
        &self,
        context: &ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, brush_core::Error> {
        let function =
            crate::modules::resolve(context.shell, &self.name).unwrap_or_else(|| self.name.clone());
        let defined = function.rsplit("::").next().unwrap_or(&function);
        let found = context
            .shell
            .funcs()
            .get(&function)
            .zip(session::signature(defined));
        let Some((registration, parameters)) = found else {
            writeln!(context.stderr(), "`{}` has no typed signature", self.name)?;
            return Ok(ExecutionResult::new(1));
        };
        let file = registration.source().source.clone();
        writeln!(
            context.stdout(),
            "{}",
            json::text(&signature_value(file, &parameters))
        )?;
        Ok(ExecutionResult::success())
    }
}

fn signature_value(file: String, parameters: &[ParameterRecord]) -> Value {
    let parameters = parameters.iter().map(parameter_value).collect();
    Value::Record(vec![
        (String::from("file"), Value::Text(file)),
        (String::from("parameters"), Value::Array(parameters)),
    ])
}

fn parameter_value(parameter: &ParameterRecord) -> Value {
    Value::Record(vec![
        (
            String::from("default"),
            Value::Text(parameter.default.clone()),
        ),
        (String::from("kind"), Value::Text(parameter.kind.to_owned())),
        (String::from("name"), Value::Text(parameter.name.clone())),
        (
            String::from("type"),
            Value::Text(parameter.type_text.clone()),
        ),
    ])
}
