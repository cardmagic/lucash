use brush_core::{ExecutionExitCode, ExecutionResult, builtins, callstack};
use std::io::Write;

/// Return the context of the current subroutine call.
#[derive(winnow_args::Args)]
#[arg(disable_help_short, disable_version_flag, disable_help_subcommand)]
pub(crate) struct CallerCommand {
    /// The number of call frames to go back.
    // Signed as in bash: a number too large for i64 is invalid, not just a missing frame.
    #[arg(positional, allow_negative_numbers)]
    expr: Vec<String>,
}

// Like bash, caller outside a call fails before it reads its words.
brush_winnow_args_adapter::impl_parse_args!(
    CallerCommand,
    parse =
        |invocation| crate::loop_count::take_words::<Self>(invocation).map(|expr| Self { expr })
);

impl<SE: brush_core::ShellExtensions> builtins::Builtin<SE> for CallerCommand {
    type Error = brush_core::Error;

    async fn execute(
        self,
        context: brush_core::ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, Self::Error> {
        let stack = context.shell.call_stack();

        // Get all frames into a vector we can easily index into.
        let is_call =
            |f: &&callstack::Frame| f.frame_type.is_function() || f.frame_type.is_script();
        let frames: Vec<_> = stack.iter().filter(is_call).collect();
        if frames.is_empty() {
            return Ok(ExecutionResult::general_error());
        }

        // See how far back we need to look. Frame N represents the Nth caller
        // (e.g., 0 = immediate caller, 1 = caller's caller, etc.).
        let operand = match self.expr.as_slice() {
            [first, rest @ ..] if first == "--" => rest.first(),
            [first, ..] if first.len() > 1 && first.starts_with('-') => {
                let name = &context.command_name;
                writeln!(context.stderr(), "{name}: {first}: invalid option")?;
                return Ok(ExecutionExitCode::InvalidUsage.into());
            }
            operands => operands.first(),
        };
        let expr = match operand.map(|text| (text, text.trim().parse::<i64>())) {
            None => 0,
            Some((_, Ok(n))) => n,
            Some((text, _)) => {
                writeln!(
                    context.stderr(),
                    "{}: {text}: invalid number",
                    context.command_name
                )?;
                return Ok(ExecutionExitCode::InvalidUsage.into());
            }
        };

        // Look for the last-known location in the parent of frame N.
        let Some(calling_frame) = usize::try_from(expr)
            .ok()
            .and_then(|n| n.checked_add(1))
            .and_then(|n| frames.get(n))
        else {
            let top = stack.iter().skip_while(|f| !is_call(f)).nth(1);
            if let (None, [_], Some(top)) = (operand, frames.as_slice(), top) {
                let line = top.current_line().unwrap_or(1);
                writeln!(context.stdout(), "{line} NULL")?;
                return Ok(ExecutionResult::success());
            }
            return Ok(ExecutionResult::general_error());
        };

        let line = calling_frame.current_line().unwrap_or(1);
        let filename = &calling_frame.source_info.source;

        // When the expr is provided, we display "LINE FUNCTION_NAME FILENAME"
        // When the expr is omitted, we only display "LINE FILENAME"
        if operand.is_some() {
            let function_name = match &calling_frame.frame_type {
                callstack::FrameType::Function(func_call) => func_call.name(),
                callstack::FrameType::Script(..) => "source".into(),
                _ => "".into(),
            };

            writeln!(context.stdout(), "{line} {function_name} {filename}")?;
        } else {
            writeln!(context.stdout(), "{line} {filename}")?;
        }

        Ok(ExecutionResult::success())
    }
}
