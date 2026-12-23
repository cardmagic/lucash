//! The loop count that `break` and `continue` read.

use std::io::Write;

use brush_core::builtins::{ContentOptions, ContentType, Invocation, ParseArgs, UsageError};
use brush_core::{ExecutionControlFlow, ExecutionExitCode, ExecutionResult};

/// Takes the words of a `break` or `continue` as given. Only a `--help` first is read
/// here; the rest is read once the builtin knows that a loop encloses it.
///
/// # Errors
///
/// Returns the help of `B` when the first word is `--help`.
pub(crate) fn take_words<B: ParseArgs>(
    invocation: Invocation<'_>,
) -> Result<Vec<String>, UsageError> {
    let name = invocation.name();
    let words: Vec<String> = invocation
        .into_args()
        .into_iter()
        .map(String::from)
        .collect();
    if words.first().is_none_or(|word| word != "--help") {
        return Ok(words);
    }
    let help = B::content(name, ContentType::DetailedHelp, &ContentOptions::default())
        .map_err(|error| UsageError::new(error.to_string()))?;
    Err(UsageError::help(help.trim_end()))
}

/// Runs a `break` or `continue` with its words. `flow` gives the control flow that leaves
/// the given number of loops past the innermost one.
///
/// # Errors
///
/// Returns an error if a message can't be written.
pub(crate) fn leave_loops<SE: brush_core::ShellExtensions>(
    context: &brush_core::ExecutionContext<'_, SE>,
    words: &[String],
    flow: fn(usize) -> ExecutionControlFlow,
) -> Result<ExecutionResult, brush_core::Error> {
    let name = &context.command_name;
    let loops = context.shell.call_stack().loop_depth();
    if loops == 0 {
        writeln!(
            context.stderr(),
            "{name}: only meaningful in a `for', `while', or `until' loop"
        )?;
        return Ok(ExecutionResult::success());
    }

    let operands = match words {
        [first, rest @ ..] if first == "--" => rest,
        _ => words,
    };
    let leave_all = ExecutionControlFlow::BreakLoop { levels: loops - 1 };
    let text = operands.first().map_or("1", String::as_str);
    let Some(count) = parse_count(text) else {
        writeln!(
            context.stderr(),
            "{name}: {text}: numeric argument required"
        )?;
        let abort = if context.shell.options().interactive {
            leave_all
        } else {
            ExecutionControlFlow::ExitShell
        };
        return Ok(with_flow(ExecutionExitCode::InvalidUsage, abort));
    };
    if operands.len() > 1 {
        writeln!(context.stderr(), "{name}: too many arguments")?;
        let error = brush_core::Error::from(brush_core::ErrorKind::TooManyArguments);
        return Err(error.into_line_abandoning().into_reported());
    }

    if count < 1 {
        writeln!(context.stderr(), "{name}: {text}: loop count out of range")?;
        return Ok(with_flow(ExecutionExitCode::GeneralError, leave_all));
    }

    let count = usize::try_from(count).unwrap_or(usize::MAX);
    Ok(with_flow(
        ExecutionExitCode::Success,
        flow(count.min(loops) - 1),
    ))
}

/// Reads a loop count: a decimal number of 64 bits, with an optional sign, and with
/// blanks before and after it.
pub(crate) fn parse_count(text: &str) -> Option<i64> {
    text.trim_matches(|c| matches!(c, ' ' | '\t' | '\n' | '\x0b' | '\x0c' | '\r'))
        .parse()
        .ok()
}

fn with_flow(exit_code: ExecutionExitCode, flow: ExecutionControlFlow) -> ExecutionResult {
    let mut result = ExecutionResult::from(exit_code);
    result.next_control_flow = flow;
    result
}

#[cfg(test)]
mod tests {
    use super::parse_count;

    #[test]
    fn a_count_takes_blanks_a_sign_and_zeros() {
        assert_eq!(parse_count("\x0b 2\x0c"), Some(2));
        assert_eq!(parse_count("+0002"), Some(2));
        assert_eq!(parse_count("-9223372036854775808"), Some(i64::MIN));
    }

    #[test]
    fn a_count_is_a_decimal_number_of_64_bits() {
        assert_eq!(parse_count("0x1"), None);
        assert_eq!(parse_count("9223372036854775808"), None);
        assert_eq!(parse_count(" "), None);
        assert_eq!(parse_count("\u{a0}1"), None);
    }
}
