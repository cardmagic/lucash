//! The `__lucash_check` builtin: a check of text against a type that only
//! reports. It prints why the text does not convert and returns 1, and it
//! does not stop the script. The standard library uses it, for example
//! `std:cli` for the value of an option.

use std::io::Write as _;

use brush_core::{
    ExecutionContext, ExecutionResult, ShellExtensions,
    builtins::{Builtin, ContentOptions, ContentType, Invocation, ParseArgs, UsageError},
};

use crate::{
    conversion::{describe, from_text, noun},
    type_alias,
    value::Value,
};

const USAGE: &str = "usage: __lucash_check TYPE TEXT FILE";

/// Checks TEXT against TYPE, with the aliases of FILE. The status is 0 if
/// the text converts, 1 with the reason on standard output if it does not,
/// and 2 with the error on standard error if the type does not resolve.
pub struct QuietCheck {
    type_text: String,
    text: String,
    file: String,
}

impl ParseArgs for QuietCheck {
    fn content(
        name: &str,
        _content_type: ContentType,
        _options: &ContentOptions,
    ) -> Result<String, brush_core::Error> {
        Ok(format!(
            "{name}: reports whether text converts to a lucash type"
        ))
    }

    fn parse(invocation: Invocation<'_>) -> Result<Self, UsageError> {
        let words: Vec<String> = invocation.args().iter().map(ToString::to_string).collect();
        let [type_text, text, file] =
            <[String; 3]>::try_from(words).map_err(|_words| UsageError::new(USAGE))?;
        Ok(Self {
            type_text,
            text,
            file,
        })
    }
}

impl<SE: ShellExtensions> Builtin<SE> for QuietCheck {
    type Error = brush_core::Error;

    fn execute(
        self,
        context: ExecutionContext<'_, SE>,
    ) -> impl Future<Output = Result<ExecutionResult, Self::Error>> + Send {
        std::future::ready(self.check(&context))
    }
}

impl QuietCheck {
    fn check<SE: ShellExtensions>(
        &self,
        context: &ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, brush_core::Error> {
        let expected = match type_alias::resolve_in(context.shell, &self.type_text, &self.file) {
            Ok(expected) => expected,
            Err(message) => {
                writeln!(context.stderr(), "{message}")?;
                return Ok(ExecutionResult::new(2));
            }
        };
        if from_text(&expected, &self.text).is_some() {
            return Ok(ExecutionResult::success());
        }
        let reason = describe(&expected, &Value::Text(self.text.clone()));
        writeln!(
            context.stdout(),
            "must be {}, but {reason}",
            noun(&expected)
        )?;
        Ok(ExecutionResult::new(1))
    }
}
