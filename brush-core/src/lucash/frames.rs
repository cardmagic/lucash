//! Type errors at the end of a function body.

use crate::{ExecutionParameters, ExecutionResult, Shell, error, extensions::ShellExtensions};

/// Shows a type error of a function body while the frame of the function is
/// current, so the error names the line in the body and not the line of the
/// call. The error becomes the result of the call: status 2, and the end of
/// a shell that is not interactive. Each other result stays as it is.
pub(crate) fn report_in_frame(
    shell: &Shell<impl ShellExtensions>,
    params: &ExecutionParameters,
    result: Result<ExecutionResult, error::Error>,
) -> Result<ExecutionResult, error::Error> {
    match result {
        Err(err) if matches!(err.kind(), error::ErrorKind::LucashTypeError(_)) => {
            let _ = shell.display_error(&mut params.stderr(shell), &err);
            Ok(err.into_result(shell))
        }
        other => other,
    }
}
