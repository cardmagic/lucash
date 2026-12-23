use brush_core::{ExecutionControlFlow, builtins};

use crate::loop_count;

/// Breaks out of a control-flow loop.
#[derive(winnow_args::Args)]
#[arg(disable_help_short, disable_version_flag, disable_help_subcommand)]
pub(crate) struct BreakCommand {
    /// If specified, indicates which nested loop to break out of.
    #[arg(positional)]
    which_loop: Vec<String>,
}

brush_winnow_args_adapter::impl_parse_args!(
    BreakCommand,
    parse = |invocation| {
        loop_count::take_words::<Self>(invocation).map(|which_loop| Self { which_loop })
    }
);

impl<SE: brush_core::ShellExtensions> builtins::Builtin<SE> for BreakCommand {
    type Error = brush_core::Error;

    async fn execute(
        self,
        context: brush_core::ExecutionContext<'_, SE>,
    ) -> Result<brush_core::ExecutionResult, Self::Error> {
        loop_count::leave_loops(&context, &self.which_loop, |levels| {
            ExecutionControlFlow::BreakLoop { levels }
        })
    }
}
