//! Run a contract body and defer its status until the postconditions have run.

use brush_core::{
    ExecutionContext, ExecutionControlFlow, ExecutionResult, ShellExtensions,
    builtins::{Builtin, ContentOptions, ContentType, Invocation, ParseArgs, UsageError},
    openfiles::OpenFile,
};
use std::io::Write as _;

const USAGE: &str = "usage: __lucash_run_body [--capture] FUNCTION [ARGUMENT]...";

#[derive(Clone)]
pub struct Outcome {
    pub status: u8,
    pub flow: ExecutionControlFlow,
    pub output: Result<Option<String>, String>,
}

#[derive(Clone, Default)]
pub struct Pending(Vec<(String, Outcome)>);

impl Pending {
    pub fn record(&mut self, name: String, outcome: Outcome) {
        self.0.push((name, outcome));
    }

    pub fn take(&mut self, function: &str) -> Option<Outcome> {
        let (name, _) = self.0.last()?;
        if name.strip_prefix(lucash_syntax::contract::BODY_PREFIX) != Some(function) {
            return None;
        }
        self.0.pop().map(|(_, outcome)| outcome)
    }
}

pub struct RunBody {
    function: String,
    arguments: Vec<String>,
    capture: bool,
}

impl ParseArgs for RunBody {
    fn content(
        name: &str,
        _content_type: ContentType,
        _options: &ContentOptions,
    ) -> Result<String, brush_core::Error> {
        Ok(format!("{name}: runs a lucash contract body"))
    }

    fn parse(invocation: Invocation<'_>) -> Result<Self, UsageError> {
        let mut words = invocation.args().iter().map(ToString::to_string).peekable();
        let capture = words.next_if(|word| word == "--capture").is_some();
        let function = words.next().ok_or_else(|| UsageError::new(USAGE))?;
        Ok(Self {
            function,
            arguments: words.collect(),
            capture,
        })
    }
}

impl<SE: ShellExtensions> Builtin<SE> for RunBody {
    type Error = brush_core::Error;

    async fn execute(
        self,
        mut context: ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, Self::Error> {
        let function = crate::modules::resolve(context.shell, &self.function);
        let function = function.as_deref().unwrap_or(&self.function);
        let body = if self.capture {
            captured(&mut context, function, &self.arguments).await
        } else {
            let params = context.params.clone();
            context
                .shell
                .invoke_function(function, self.arguments, params)
                .await
                .map(|result| (result, Ok(None)))
        };
        let (result, output) = body.unwrap_or_else(|error| {
            (
                ExecutionResult::new(2),
                Err(format!("cannot run body: {error}")),
            )
        });
        context.state_mut::<Pending>().record(
            self.function,
            Outcome {
                status: result.exit_code.into(),
                flow: result.next_control_flow,
                output,
            },
        );
        Ok(ExecutionResult::success())
    }
}

async fn captured<SE: ShellExtensions>(
    context: &mut ExecutionContext<'_, SE>,
    function: &str,
    arguments: &[String],
) -> Result<(ExecutionResult, Result<Option<String>, String>), brush_core::Error> {
    let path = crate::capture::output_path();
    let file = std::fs::File::options()
        .create_new(true)
        .read(true)
        .write(true)
        .open(&path)?;
    let mut params = context.params.clone();
    params.set_fd(1, OpenFile::from(file));
    let result = context
        .shell
        .invoke_function(function, arguments, params)
        .await;
    let output = std::fs::read_to_string(&path);
    let cleanup = std::fs::remove_file(&path);
    let output = output.and_then(|text| {
        cleanup?;
        context.stdout().write_all(text.as_bytes())?;
        Ok(Some(text))
    });
    Ok((
        result?,
        output.map_err(|error| format!("cannot capture result: {error}")),
    ))
}
