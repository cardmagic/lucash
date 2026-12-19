//! The errors of lucash type checks: their text, and their way through a
//! builtin such as `read`.

use crate::{Shell, error, extensions::ShellExtensions};

/// Returns a fatal type error with the message.
pub(crate) fn type_error(message: String) -> error::Error {
    error::Error::from(error::ErrorKind::LucashTypeError(message)).into_fatal()
}

/// Returns `file:line: error: message` at the current command. In an
/// interactive shell, the source `main` is the prompt, which has no file and
/// no line, so the error starts with `error:`.
pub(crate) fn located_message(shell: &Shell<impl ShellExtensions>, message: &str) -> String {
    let frame = shell.call_stack().current_frame();
    let file = frame.map_or("", |frame| frame.source_info.source.as_str());
    if shell.options().interactive && file == "main" {
        return format!("error: {message}\n");
    }
    let line = frame
        .and_then(crate::callstack::Frame::current_line)
        .unwrap_or(0);
    format!("{file}:{line}: error: {message}\n")
}

/// Returns the error of a builtin. A type error stays a fatal type error.
pub(crate) fn builtin_error<E: error::BuiltinError + 'static>(
    err: E,
    name: String,
) -> error::Error {
    let inner: &(dyn std::error::Error + 'static) = &err;
    match inner.downcast_ref::<error::Error>().map(error::Error::kind) {
        Some(error::ErrorKind::LucashTypeError(message)) => type_error(message.clone()),
        _ => error::ErrorKind::BuiltinError(Box::new(err), name).into(),
    }
}
