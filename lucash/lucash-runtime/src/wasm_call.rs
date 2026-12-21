//! The hidden builtin called only by validated numeric extension wrappers.

use std::io::Write as _;

use brush_core::{
    ExecutionContext, ExecutionResult, ShellExtensions,
    builtins::{Builtin, ContentOptions, ContentType, Invocation, ParseArgs, UsageError},
};

use crate::{
    modules::current_file,
    place::{Place, fail},
    wasm_extensions::WasmModules,
};

const USAGE: &str = "usage: __lucash_wasm_call EXPORT [ARGUMENT...]";

/// Runs a validated export from the current extension module.
pub struct WasmCall {
    export: String,
    words: Vec<String>,
}

impl ParseArgs for WasmCall {
    fn content(
        name: &str,
        _content_type: ContentType,
        _options: &ContentOptions,
    ) -> Result<String, brush_core::Error> {
        Ok(format!("{name}: calls a validated Wasm extension export"))
    }

    fn parse(invocation: Invocation<'_>) -> Result<Self, UsageError> {
        let mut words = invocation.args().iter().map(ToString::to_string);
        let export = words.next().ok_or_else(|| UsageError::new(USAGE))?;
        Ok(Self {
            export,
            words: words.collect(),
        })
    }
}

impl<SE: ShellExtensions> Builtin<SE> for WasmCall {
    type Error = brush_core::Error;

    fn execute(
        self,
        context: ExecutionContext<'_, SE>,
    ) -> impl Future<Output = Result<ExecutionResult, Self::Error>> + Send {
        std::future::ready(self.run(&context))
    }
}

impl WasmCall {
    fn run<SE: ShellExtensions>(
        &self,
        context: &ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, brush_core::Error> {
        let module = current_file(context.shell);
        let place = Place {
            file: module,
            line: "1",
        };
        let result = context
            .shell
            .builtin_state::<WasmModules>()
            .and_then(|modules| modules.get(module))
            .ok_or_else(|| String::from("Wasm call outside a validated extension module"))
            .and_then(|loaded| loaded.call(&self.export, &numbers(&self.words)?));
        match result {
            Ok(number) => {
                writeln!(context.stdout(), "{number}")?;
                Ok(ExecutionResult::success())
            }
            Err(message) => fail(context, &place, &message),
        }
    }
}

pub fn numbers(words: &[String]) -> Result<Vec<i64>, String> {
    if words.len() > lucash_wasm::MAX_PARAMETERS {
        return Err(String::from("too many Wasm extension arguments"));
    }
    words
        .iter()
        .enumerate()
        .map(|(index, word)| {
            lucash_syntax::wasm_declaration::integer_argument(word).map_err(|_error| {
                format!(
                    "Wasm argument {} must be a signed 64-bit integer",
                    index + 1
                )
            })
        })
        .collect()
}
