use std::io::Write;

use brush_core::{ExecutionExitCode, ExecutionResult, builtins};

/// Shift positional arguments.
#[derive(winnow_args::Args)]
#[arg(disable_help_short, disable_version_flag, disable_help_subcommand)]
pub(crate) struct ShiftCommand {
    /// Number of positions to shift the arguments by (defaults to 1).
    #[arg(positional, allow_negative_numbers)]
    n: Option<String>,

    /// Words after the count, which are too many.
    #[arg(positional)]
    extra: Vec<String>,
}

// Like bash, shift reads a word that starts with a dash as its count.
brush_winnow_args_adapter::impl_parse_args!(
    ShiftCommand,
    parse = |invocation| {
        let mut words = crate::loop_count::take_words::<Self>(invocation)?;
        if words.first().is_some_and(|word| word == "--") {
            words.remove(0);
        }
        let extra = words.split_off(words.len().min(1));
        Ok(Self {
            n: words.pop(),
            extra,
        })
    }
);

impl<SE: brush_core::ShellExtensions> builtins::Builtin<SE> for ShiftCommand {
    type Error = brush_core::Error;

    async fn execute(
        self,
        context: brush_core::ExecutionContext<'_, SE>,
    ) -> Result<brush_core::ExecutionResult, Self::Error> {
        let text = self.n.as_deref().unwrap_or("1");
        let Some(n) = crate::loop_count::parse_count(text) else {
            let (name, mut stderr) = (&context.command_name, context.stderr());
            writeln!(stderr, "{name}: {text}: numeric argument required")?;
            return Ok(ExecutionExitCode::InvalidUsage.into());
        };
        // Like bash, too many operands drop the rest of the line.
        if !self.extra.is_empty() {
            let error = brush_core::Error::from(brush_core::ErrorKind::TooManyArguments);
            return Err(error.into_line_abandoning());
        }

        if n < 0 {
            writeln!(
                context.stderr(),
                "{}: {n}: shift count out of range",
                context.command_name
            )?;
            return Ok(ExecutionResult::general_error());
        }

        let n = usize::try_from(n).unwrap_or(usize::MAX);

        let args = context.shell.current_shell_args_mut();

        if n > args.len() {
            return Ok(ExecutionResult::general_error());
        }

        args.drain(0..n);

        Ok(ExecutionResult::success())
    }
}
