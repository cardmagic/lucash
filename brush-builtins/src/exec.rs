use std::borrow::Cow;

use brush_core::{
    ErrorKind, ExecutionControlFlow, ExecutionResult, builtins, commands,
    extensions::ProcessLauncher as _, processes::ProcessWaitResult,
};

/// Exec the provided command.
#[derive(winnow_args::Args)]
#[arg(disable_help_short, disable_version_flag, disable_help_subcommand)]
pub(crate) struct ExecCommand {
    /// Exec command with an empty environment.
    #[arg(short = 'c')]
    empty_environment: bool,

    /// Exec command as a login shell.
    #[arg(short = 'l')]
    exec_as_login: bool,

    /// Pass given name as zeroth argument to command.
    #[arg(short = 'a', value_name = "NAME", allow_hyphen_values)]
    name_for_argv0: Option<String>,

    /// Command and args.
    #[arg(positional, double_dash = "automatic")]
    args: Vec<String>,
}

brush_winnow_args_adapter::impl_parse_args!(ExecCommand);

impl<SE: brush_core::ShellExtensions> builtins::Builtin<SE> for ExecCommand {
    type Error = brush_core::Error;

    async fn execute(
        self,
        context: brush_core::ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, Self::Error> {
        if self.args.is_empty() {
            // When no arguments are present, then there's nothing for us to execute -- but we need
            // to ensure that any redirections setup for this builtin get applied to the calling
            // shell instance.
            #[allow(clippy::needless_collect)]
            let fds: Vec<_> = context.iter_fds().collect();

            context.shell.replace_open_files(fds.into_iter());
            return Ok(ExecutionResult::success());
        }

        let mut argv0 = Cow::Borrowed(self.name_for_argv0.as_ref().unwrap_or(&self.args[0]));

        if self.exec_as_login {
            argv0 = Cow::Owned(std::format!("-{argv0}"));
        }

        // Resolve the program as running it as a command would.
        let Some(program) = context.shell.resolve_external_command(&self.args[0]) else {
            let error = ErrorKind::CommandNotFound(self.args[0].clone()).into();
            return Err(fatal_unless_kept(context.shell.options(), error));
        };
        let relative = program.strip_prefix(".").unwrap_or(&program);
        let program = context.shell.absolute_path(relative);

        let request = commands::compose_launch_request(
            &context,
            &program,
            argv0.as_str(),
            &self.args[1..],
            if self.empty_environment {
                commands::ProgramEnvironment::Empty
            } else {
                commands::ProgramEnvironment::Exported
            },
        );

        if context.shell.is_subshell() {
            // Like bash, exec in a subshell ends the subshell, also when the program can't start.
            context
                .shell
                .traps_mut()
                .remove_handlers(brush_core::traps::TrapSignal::Exit);
            let mut child = match context.shell.process_launcher().spawn(request) {
                Ok(child) => child,
                Err(error) => {
                    let error = launch_error(program, &self.args[0], error);
                    return Err(brush_core::Error::from(error).into_fatal());
                }
            };
            let ProcessWaitResult::Completed(mut result) = child.wait().await? else {
                return Ok(child.stopped_result());
            };
            result.next_control_flow = ExecutionControlFlow::ExitShell;
            return Ok(result);
        }

        let exec_error = context.shell.process_launcher().exec(request);
        let error = launch_error(program, &self.args[0], exec_error);
        let error = fatal_unless_kept(context.shell.options(), error.into());
        if error.is_fatal() {
            context
                .shell
                .traps_mut()
                .remove_handlers(brush_core::traps::TrapSignal::Exit);
        }
        Err(error)
    }
}

/// Returns the error for a program that `exec` can't start.
fn launch_error(program: std::path::PathBuf, name: &str, error: std::io::Error) -> ErrorKind {
    if error.kind() == std::io::ErrorKind::NotFound {
        ErrorKind::ProgramNotFound(program)
    } else {
        ErrorKind::FailedToExecuteCommand(name.to_owned(), error)
    }
}

/// Like bash, an error of a failed exec ends a shell that isn't interactive, unless `execfail`
/// is set.
const fn fatal_unless_kept(
    options: &brush_core::options::RuntimeOptions,
    error: brush_core::Error,
) -> brush_core::Error {
    if options.interactive || options.exit_on_exec_fail {
        error
    } else {
        error.into_fatal()
    }
}
