use std::io::Write;

use brush_core::{ExecutionControlFlow, ExecutionExitCode, ExecutionResult, builtins};

/// Return from the current function.
#[derive(winnow_args::Args)]
#[arg(disable_help_short, disable_version_flag, disable_help_subcommand)]
pub(crate) struct ReturnCommand {
    /// The exit code to return.
    #[arg(positional, allow_negative_numbers)]
    code: Vec<String>,
}

// Like bash, `return -Z` is a status that isn't a number.
brush_winnow_args_adapter::impl_parse_args!(
    ReturnCommand,
    parse =
        |invocation| crate::loop_count::take_words::<Self>(invocation).map(|code| Self { code })
);

impl<SE: brush_core::ShellExtensions> builtins::Builtin<SE> for ReturnCommand {
    type Error = brush_core::Error;

    async fn execute(
        self,
        context: brush_core::ExecutionContext<'_, SE>,
    ) -> Result<brush_core::ExecutionResult, Self::Error> {
        let operands = match self.code.as_slice() {
            [first, rest @ ..] if first == "--" => rest,
            operands => operands,
        };
        let code_8bit = match crate::exit::status_operand(&context, operands)? {
            crate::exit::StatusOperand::Missing => context.shell.last_exit_status(),
            crate::exit::StatusOperand::Status(code) => code,
            crate::exit::StatusOperand::NotNumeric if context.shell.options().posix_mode => {
                return Ok(ExecutionExitCode::InvalidUsage.into());
            }
            crate::exit::StatusOperand::NotNumeric => ExecutionExitCode::InvalidUsage.into(),
        };

        if context.shell.in_function() || context.shell.in_sourced_script() {
            let mut result = ExecutionResult::new(code_8bit);
            result.next_control_flow = ExecutionControlFlow::ReturnFromFunctionOrScript;

            Ok(result)
        } else {
            let _ = writeln!(
                context.stderr(),
                "return: can only be used in a function or sourced script"
            );
            Ok(ExecutionExitCode::InvalidUsage.into())
        }
    }
}
