use std::io::Write;

use brush_core::{ExecutionExitCode, ExecutionResult, builtins};

/// Suspend the shell.
#[derive(winnow_args::Args)]
#[arg(disable_help_short, disable_version_flag, disable_help_subcommand)]
pub(crate) struct SuspendCommand {
    /// Force suspend login shells.
    #[arg(short = 'f')]
    force: bool,

    /// Operands, which suspend takes none of.
    #[arg(positional)]
    operands: Vec<String>,
}

brush_winnow_args_adapter::impl_parse_args!(SuspendCommand);

impl<SE: brush_core::ShellExtensions> builtins::Builtin<SE> for SuspendCommand {
    type Error = brush_core::Error;

    async fn execute(
        self,
        context: brush_core::ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, Self::Error> {
        if !self.operands.is_empty() {
            let error = brush_core::Error::from(brush_core::ErrorKind::TooManyArguments);
            return Err(error.into_line_abandoning());
        }
        if context.shell.options().login_shell && !self.force {
            writeln!(context.stderr(), "login shell cannot be suspended")?;
            return Ok(ExecutionExitCode::InvalidUsage.into());
        }
        if !self.force && !context.shell.options().enable_job_control {
            writeln!(
                context.stderr(),
                "{}: cannot suspend: no job control",
                context.command_name
            )?;
            return Ok(ExecutionResult::general_error());
        }

        #[expect(clippy::cast_possible_wrap)]
        brush_core::sys::signal::kill_process(
            std::process::id() as i32,
            brush_core::traps::TrapSignal::Signal(nix::sys::signal::SIGSTOP),
        )?;

        Ok(ExecutionResult::success())
    }
}
