//! The place of a runtime error: a line of a file, or the interactive
//! prompt.

use std::{borrow::Cow, io::Write as _};

use brush_core::{ExecutionContext, ExecutionControlFlow, ExecutionResult, Shell, ShellExtensions};

/// The source name that brush gives to the commands of the prompt, and so
/// to a function that the prompt defines.
const PROMPT_SOURCE: &str = "main";

/// A line of a file. At the interactive prompt, the file is `$0` for a
/// command and `main` for a function that the prompt defines.
pub struct Place<'text> {
    /// The file, or a name of the prompt.
    pub file: &'text str,
    /// The line in the file.
    pub line: &'text str,
}

impl Place<'_> {
    /// Returns the text before `error:`. A line of a file gives
    /// `file:line: `. The prompt gives no text, because it has no file.
    /// `prompt` is `$0` of an interactive shell, and `None` otherwise.
    pub fn start(&self, prompt: Option<&str>) -> String {
        let at_prompt = prompt.is_some_and(|name| self.file == name || self.file == PROMPT_SOURCE);
        if at_prompt {
            return String::new();
        }
        format!("{}:{}: ", self.file, self.line)
    }
}

/// Returns `$0` if the shell reads commands at an interactive prompt.
fn prompt<SE: ShellExtensions>(shell: &Shell<SE>) -> Option<Cow<'_, str>> {
    if !shell.options().interactive {
        return None;
    }
    shell.current_shell_name()
}

/// Writes an error at the place to stderr and returns status 2. A script
/// stops. An interactive shell keeps running.
pub fn fail<SE: ShellExtensions>(
    context: &ExecutionContext<'_, SE>,
    place: &Place<'_>,
    message: &str,
) -> Result<ExecutionResult, brush_core::Error> {
    let start = place.start(prompt(context.shell).as_deref());
    writeln!(context.stderr(), "{start}error: {message}")?;
    let mut result = ExecutionResult::new(2);
    if !context.shell.options().interactive {
        result.next_control_flow = ExecutionControlFlow::ExitShell;
    }
    Ok(result)
}
