use brush_core::{ExecutionControlFlow, builtins};

use crate::loop_count;

/// Continue to the next iteration of a control-flow loop.
#[derive(winnow_args::Args)]
#[arg(disable_help_short, disable_version_flag, disable_help_subcommand)]
pub(crate) struct ContinueCommand {
    /// If specified, indicates which nested loop to continue to the next iteration of.
    #[arg(positional)]
    which_loop: Vec<String>,
}

brush_winnow_args_adapter::impl_parse_args!(
    ContinueCommand,
    parse = |invocation| {
        loop_count::take_words::<Self>(invocation).map(|which_loop| Self { which_loop })
    }
);

impl<SE: brush_core::ShellExtensions> builtins::Builtin<SE> for ContinueCommand {
    type Error = brush_core::Error;

    async fn execute(
        self,
        context: brush_core::ExecutionContext<'_, SE>,
    ) -> Result<brush_core::ExecutionResult, Self::Error> {
        loop_count::leave_loops(&context, &self.which_loop, |levels| {
            ExecutionControlFlow::ContinueLoop { levels }
        })
    }
}
