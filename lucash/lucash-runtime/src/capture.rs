//! The `__lucash_capture` builtin: it runs a function with its standard
//! output in a temporary file, then writes the output to the real standard
//! output and keeps a copy for `__lucash_ensure`, where it is `result`.
//! The function runs in the current shell, so its changes stay.

use std::{
    io::Write as _,
    path::PathBuf,
    sync::atomic::{AtomicU64, Ordering},
};

use brush_core::{
    ExecutionContext, ExecutionResult, ShellExtensions,
    builtins::{Builtin, ContentOptions, ContentType, Invocation, ParseArgs, UsageError},
    openfiles::OpenFile,
};

const USAGE: &str = "usage: __lucash_capture FUNCTION [ARGUMENT]...";

/// The output of the last function that `__lucash_capture` ran.
#[derive(Clone)]
pub struct CapturedOutput(pub String);

/// Runs a function and keeps a copy of its output.
pub struct Capture {
    function: String,
    arguments: Vec<String>,
}

impl ParseArgs for Capture {
    fn content(
        name: &str,
        _content_type: ContentType,
        _options: &ContentOptions,
    ) -> Result<String, brush_core::Error> {
        Ok(format!(
            "{name}: runs a lucash function and keeps its output"
        ))
    }

    fn parse(invocation: Invocation<'_>) -> Result<Self, UsageError> {
        let words: Vec<String> = invocation.args().iter().map(ToString::to_string).collect();
        let [function, arguments @ ..] = words.as_slice() else {
            return Err(UsageError::new(USAGE));
        };
        Ok(Self {
            function: function.clone(),
            arguments: arguments.to_vec(),
        })
    }
}

impl<SE: ShellExtensions> Builtin<SE> for Capture {
    type Error = brush_core::Error;

    async fn execute(
        self,
        context: ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, Self::Error> {
        let path = output_path();
        let file = std::fs::File::options()
            .create_new(true)
            .read(true)
            .write(true)
            .open(&path)?;
        let mut params = context.params.clone();
        params.set_fd(1, OpenFile::from(file));
        let result = context
            .shell
            .invoke_function(&self.function, &self.arguments, params)
            .await;
        let output = std::fs::read_to_string(&path).unwrap_or_default();
        std::fs::remove_file(&path)?;
        context.stdout().write_all(output.as_bytes())?;
        context.shell.set_builtin_state(CapturedOutput(output));
        result
    }
}

/// Returns a new path for the output of one call.
pub fn output_path() -> PathBuf {
    static CALLS: AtomicU64 = AtomicU64::new(0);
    let call = CALLS.fetch_add(1, Ordering::Relaxed);
    let token = lucash_lv::temporary::process_token();
    lucash_lv::temporary::folder().join(format!("lucash-output-{token}-{call}"))
}
