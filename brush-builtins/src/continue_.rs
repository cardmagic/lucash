use std::io::Write;

use brush_core::{ExecutionControlFlow, ExecutionResult, builtins};

/// Continue to the next iteration of a control-flow loop.
#[derive(winnow_args::Args)]
#[arg(disable_help_short, disable_version_flag, disable_help_subcommand)]
pub(crate) struct ContinueCommand {
    /// If specified, indicates which nested loop to continue to the next iteration of.
    #[arg(positional, default = "1", allow_negative_numbers)]
    which_loop: i8,
}

brush_winnow_args_adapter::impl_parse_args!(ContinueCommand);

impl<SE: brush_core::ShellExtensions> builtins::Builtin<SE> for ContinueCommand {
    type Error = brush_core::Error;

    async fn execute(
        self,
        context: brush_core::ExecutionContext<'_, SE>,
    ) -> Result<brush_core::ExecutionResult, Self::Error> {
        let loops = context.shell.call_stack().loop_depth();
        if loops == 0 {
            writeln!(
                context.stderr(),
                "{}: only meaningful in a `for', `while', or `until' loop",
                context.command_name
            )?;
            return Ok(ExecutionResult::success());
        }

        // A count that isn't positive is reported.
        if self.which_loop <= 0 {
            writeln!(
                context.stderr(),
                "{}: {}: loop count out of range",
                context.command_name,
                self.which_loop
            )?;
            let mut result = ExecutionResult::general_error();
            result.next_control_flow = ExecutionControlFlow::BreakLoop { levels: loops - 1 };
            return Ok(result);
        }

        let mut result = ExecutionResult::success();

        let count = usize::from(self.which_loop.unsigned_abs());
        result.next_control_flow = ExecutionControlFlow::ContinueLoop {
            levels: count.min(loops) - 1,
        };

        Ok(result)
    }
}
