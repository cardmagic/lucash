use brush_core::{ExecutionResult, builtins};
use winnow_args::value::Signed;

/// Pop a path from the current directory stack.
#[derive(winnow_args::Args)]
#[arg(disable_help_short, disable_version_flag, disable_help_subcommand)]
pub(crate) struct PopdCommand {
    /// Pop the path without changing the current working directory.
    #[arg(short = 'n')]
    no_directory_change: bool,

    /// Remove the `+N`th directory from the left of the listing of `dirs`, or
    /// the `-N`th from the right. If repeated, the last one is used.
    #[arg(positional, numeric, value_name = "INDEX")]
    indices: Vec<Signed<usize>>,
}

brush_winnow_args_adapter::impl_parse_args!(PopdCommand);

impl<SE: brush_core::ShellExtensions> builtins::Builtin<SE> for PopdCommand {
    type Error = crate::dirs::DirError;

    async fn execute(
        self,
        context: brush_core::ExecutionContext<'_, SE>,
    ) -> Result<brush_core::ExecutionResult, Self::Error> {
        let len = context.shell.directory_stack().len();
        if len == 0 {
            return Err(crate::dirs::DirError::DirStackEmpty);
        }
        let index = self.indices.last().copied().unwrap_or(Signed::Plus(0));
        let Some(i) = crate::dirs::resolve(index, len + 1) else {
            return Ok(crate::dirs::report_out_of_range(&context, index)?);
        };
        let popped = context.shell.directory_stack_mut().remove(len - i.max(1));
        if i == 0 && !self.no_directory_change {
            context.shell.set_working_dir(&popped)?;
        }

        // Display dirs.
        let dirs_cmd = crate::dirs::DirsCommand::default();
        // The change to the stack decides the status, not the listing.
        let _ = dirs_cmd.execute(context).await?;

        Ok(ExecutionResult::success())
    }
}
