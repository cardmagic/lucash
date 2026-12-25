//! The hidden builtin of `std:wasm`, which runs a Wasm program.

use std::path::PathBuf;

use brush_core::{
    ExecutionContext, ExecutionResult, ShellExtensions,
    builtins::{Builtin, ContentOptions, ContentType, Invocation, ParseArgs, UsageError},
};
use lucash_wasm::program::{Program, run};

use crate::{
    modules::current_file,
    place::{Place, fail},
};

const USAGE: &str = "usage: __lucash_wasm_run COUNT MODULE [NUMBER...] [FILE...]";

/// Runs a module file with whole numbers and with files that it can read.
pub struct WasmRun {
    module: String,
    numbers: Vec<String>,
    files: Vec<String>,
}

impl ParseArgs for WasmRun {
    fn content(
        name: &str,
        _content_type: ContentType,
        _options: &ContentOptions,
    ) -> Result<String, brush_core::Error> {
        Ok(format!("{name}: runs a Wasm program as machine code"))
    }

    fn parse(invocation: Invocation<'_>) -> Result<Self, UsageError> {
        let mut words = invocation.args().iter().map(ToString::to_string);
        let count = words
            .next()
            .and_then(|word| word.parse().ok())
            .ok_or_else(|| UsageError::new(USAGE))?;
        let module = words.next().ok_or_else(|| UsageError::new(USAGE))?;
        let numbers: Vec<String> = words.by_ref().take(count).collect();
        if numbers.len() != count {
            return Err(UsageError::new(USAGE));
        }
        Ok(Self {
            module,
            numbers,
            files: words.collect(),
        })
    }
}

impl<SE: ShellExtensions> Builtin<SE> for WasmRun {
    type Error = brush_core::Error;

    fn execute(
        self,
        context: ExecutionContext<'_, SE>,
    ) -> impl Future<Output = Result<ExecutionResult, Self::Error>> + Send {
        std::future::ready(self.run(&context))
    }
}

impl WasmRun {
    fn run<SE: ShellExtensions>(
        &self,
        context: &ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, brush_core::Error> {
        match self.status(context) {
            Ok(status) => Ok(ExecutionResult::new(status)),
            Err(message) => {
                let place = Place {
                    file: current_file(context.shell),
                    line: "1",
                };
                fail(context, &place, &message)
            }
        }
    }

    fn status<SE: ShellExtensions>(
        &self,
        context: &ExecutionContext<'_, SE>,
    ) -> Result<u8, String> {
        let path = context.shell.absolute_path(&self.module);
        let bytes = std::fs::read(&path)
            .map_err(|error| format!("cannot read {}: {error}", path.display()))?;
        let status = run(
            &bytes,
            Program {
                files: self.paths(context),
                parameters: numbers(&self.numbers)?,
                output: Box::new(context.stdout()),
                errors: Box::new(context.stderr()),
            },
        )?;
        Ok(u8::try_from(status).unwrap_or(2))
    }

    fn paths<SE: ShellExtensions>(&self, context: &ExecutionContext<'_, SE>) -> Vec<PathBuf> {
        self.files
            .iter()
            .map(|file| context.shell.absolute_path(file))
            .collect()
    }
}

fn numbers(words: &[String]) -> Result<Vec<i64>, String> {
    words
        .iter()
        .map(|word| {
            lucash_syntax::wasm_declaration::integer_argument(word)
                .map_err(|_error| format!("a Wasm program takes whole numbers, not `{word}`"))
        })
        .collect()
}
