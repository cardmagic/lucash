use std::io::Write;

use brush_core::{ExecutionControlFlow, ExecutionExitCode, ExecutionResult, builtins};

/// Exit the shell.
#[derive(winnow_args::Args)]
#[arg(disable_help_short, disable_version_flag, disable_help_subcommand)]
pub(crate) struct ExitCommand {
    /// The exit code to return.
    #[arg(positional, allow_negative_numbers)]
    code: Vec<String>,
}

// Like bash, `exit -Z` is a status that isn't a number, and logout outside a login shell fails
// before it reads its words.
brush_winnow_args_adapter::impl_parse_args!(
    ExitCommand,
    parse =
        |invocation| crate::loop_count::take_words::<Self>(invocation).map(|code| Self { code })
);

impl<SE: brush_core::ShellExtensions> builtins::Builtin<SE> for ExitCommand {
    type Error = brush_core::Error;

    async fn execute(
        self,
        context: brush_core::ExecutionContext<'_, SE>,
    ) -> Result<brush_core::ExecutionResult, Self::Error> {
        if context.command_name == "logout" && !context.shell.options().login_shell {
            let name = &context.command_name;
            writeln!(context.stderr(), "{name}: not login shell: use `exit'")?;
            return Ok(ExecutionResult::general_error());
        }
        let operands = match self.code.as_slice() {
            [first, rest @ ..] if first == "--" => rest,
            operands => operands,
        };
        let code_8bit = match status_operand(&context, operands)? {
            StatusOperand::Missing => context.shell.last_exit_status(),
            StatusOperand::Status(code) => code,
            StatusOperand::NotNumeric => return Ok(ExecutionExitCode::InvalidUsage.into()),
        };

        let mut result = ExecutionResult::new(code_8bit);
        result.next_control_flow = ExecutionControlFlow::ExitShell;

        Ok(result)
    }
}

/// The status operand of `exit` or `return`.
pub(crate) enum StatusOperand {
    Missing,
    Status(u8),
    NotNumeric,
}

/// Reads the status operand of `exit` or `return`, as bash does: a number, with blanks around
/// it. A word that isn't a number is reported. More than one operand is an error that drops
/// the rest of the line.
pub(crate) fn status_operand(
    context: &brush_core::ExecutionContext<'_, impl brush_core::ShellExtensions>,
    operands: &[String],
) -> Result<StatusOperand, brush_core::Error> {
    let Some(first) = operands.first() else {
        return Ok(StatusOperand::Missing);
    };
    let Some(code) = crate::loop_count::parse_count(first) else {
        let name = &context.command_name;
        writeln!(
            context.stderr(),
            "{name}: {first}: numeric argument required"
        )?;
        return Ok(StatusOperand::NotNumeric);
    };
    if operands.len() > 1 {
        let error = brush_core::Error::from(brush_core::ErrorKind::TooManyArguments);
        return Err(error.into_line_abandoning());
    }
    #[expect(clippy::cast_sign_loss)]
    Ok(StatusOperand::Status((code & 0xFF) as u8))
}
