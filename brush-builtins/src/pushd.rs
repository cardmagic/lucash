use brush_core::{ExecutionResult, builtins};
use winnow_args::value::Signed;

/// Push a path onto the current directory stack.
#[derive(winnow_args::Args)]
#[arg(disable_help_short, disable_version_flag, disable_help_subcommand)]
pub(crate) struct PushdCommand {
    /// Push the path without changing the current working directory.
    #[arg(short = 'n')]
    no_directory_change: bool,

    /// Rotate the stack so that the `+N`th directory from the left of the
    /// listing of `dirs`, or the `-N`th from the right, is at the top.
    #[arg(positional, numeric, value_name = "INDEX")]
    index: Option<Signed<usize>>,

    /// Directory to push on the directory stack. Without one, the top two
    /// directories on the stack are exchanged.
    #[arg(positional)]
    dir: Option<String>,
}

brush_winnow_args_adapter::impl_parse_args!(PushdCommand);

/// Rotates the directories that `dirs` lists so that the one at `index` comes
/// first, and leaves the others on the stack. Returns the first one, or `None`
/// if `index` is out of range.
fn rotate<SE: brush_core::ShellExtensions>(
    shell: &mut brush_core::Shell<SE>,
    index: Signed<usize>,
) -> Option<std::path::PathBuf> {
    let mut dirs: Vec<_> = shell.directory_stack().iter().rev().cloned().collect();
    dirs.insert(0, shell.working_dir().to_path_buf());
    let i = crate::dirs::resolve(index, dirs.len())?;
    dirs.rotate_left(i);
    let top = dirs.remove(0);
    *shell.directory_stack_mut() = dirs.into_iter().rev().collect();
    Some(top)
}

impl<SE: brush_core::ShellExtensions> builtins::Builtin<SE> for PushdCommand {
    type Error = crate::dirs::DirError;

    async fn execute(
        self,
        context: brush_core::ExecutionContext<'_, SE>,
    ) -> Result<brush_core::ExecutionResult, Self::Error> {
        if let Some(index) = self.index {
            let Some(top) = rotate(context.shell, index) else {
                if context.shell.directory_stack().is_empty() {
                    return Err(crate::dirs::DirError::DirStackEmpty);
                }
                return Ok(crate::dirs::report_out_of_range(&context, index)?);
            };
            if self.no_directory_change {
                return Ok(ExecutionResult::success());
            }
            context.shell.set_working_dir(&top)?;
        } else if let Some(dir) = &self.dir {
            if self.no_directory_change {
                context
                    .shell
                    .directory_stack_mut()
                    .push(std::path::PathBuf::from(dir));
            } else {
                let prev_working_dir = context.shell.working_dir().to_path_buf();

                let dir = std::path::Path::new(dir);
                context.shell.set_working_dir(dir)?;

                context.shell.directory_stack_mut().push(prev_working_dir);
            }
        } else {
            // With no directory, exchange the current directory with the one on top of
            // the stack.
            let Some(top) = context.shell.directory_stack().last().cloned() else {
                return Err(crate::dirs::DirError::NoOtherDirectory);
            };

            // As in bash, -n leaves both the stack and the current directory alone here.
            if self.no_directory_change {
                return Ok(ExecutionResult::success());
            }

            let prev_working_dir = context.shell.working_dir().to_path_buf();
            context.shell.set_working_dir(&top)?;

            let stack = context.shell.directory_stack_mut();
            stack.pop();
            stack.push(prev_working_dir);
        }

        // Display dirs.
        let dirs_cmd = crate::dirs::DirsCommand::default();
        // The change to the stack decides the status, not the listing.
        let _ = dirs_cmd.execute(context).await?;

        Ok(ExecutionResult::success())
    }
}
