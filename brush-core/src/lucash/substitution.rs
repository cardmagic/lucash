//! Command substitutions in lucash strings, such as `"$(date)"`.

use crate::{Shell, error, extensions::ShellExtensions, interp::ExecutionParameters};

/// Runs a command in a subshell and returns its output, the same way that
/// `$( … )` does in bash. The output keeps its last newlines.
pub async fn command_output<SE: ShellExtensions>(
    shell: &mut Shell<SE>,
    params: &ExecutionParameters,
    command: String,
) -> Result<String, error::Error> {
    crate::commands::invoke_command_in_subshell_and_get_output(shell, params, command).await
}
