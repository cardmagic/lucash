use std::{ffi::OsString, io::Write, ops::ControlFlow};
use uucore::format;

use brush_core::{Error, ErrorKind, ExecutionResult, builtins, escape, expansion};

/// Format a string.
#[derive(winnow_args::Args)]
#[arg(disable_help_short, disable_version_flag, disable_help_subcommand)]
pub(crate) struct PrintfCommand {
    /// If specified, the output of the command is assigned to this variable.
    #[arg(short = 'v', allow_hyphen_values)]
    output_variables: Vec<String>,

    /// Format string + arguments to the format string.
    #[arg(positional, stop_flags, required)]
    format_and_args: Vec<String>,
}

brush_winnow_args_adapter::impl_parse_args!(PrintfCommand);

impl<SE: brush_core::ShellExtensions> builtins::Builtin<SE> for PrintfCommand {
    type Error = brush_core::Error;

    async fn execute(
        self,
        context: brush_core::ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, Self::Error> {
        // Every -v name must be valid, not just the last one, which is used.
        let parser_options = context.shell.parser_options();
        if let Some(invalid) = self
            .output_variables
            .iter()
            .find(|name| !valid_output_variable(name, &parser_options))
        {
            writeln!(
                context.stderr(),
                "{}: `{invalid}': not a valid identifier",
                context.command_name
            )?;
            return Ok(ExecutionResult::new(2));
        }

        // uucore reports an argument that isn't a number (`%d abc`) on stderr
        // and in its exit code, then formats it as 0 and carries on; the
        // exit code is how we return 1 for it, as bash does.
        uucore::error::set_exit_code(0);

        if let Some(variable_name) = self.output_variables.last() {
            // Format to a u8 vector.
            let mut result: Vec<u8> = vec![];
            format(self.format_and_args.as_slice(), &mut result)?;

            // Convert to a string.
            let result_str = String::from_utf8(result).map_err(|_| {
                brush_core::ErrorKind::PrintfInvalidUsage("invalid UTF-8 output".into())
            })?;

            // Assign to the selected variable.
            expansion::assign_to_named_parameter(
                context.shell,
                &context.params,
                variable_name,
                result_str,
            )
            .await?;
        } else {
            format(self.format_and_args.as_slice(), context.stdout())?;
            context.stdout().flush()?;
        }

        Ok(ExecutionResult::new(u8::from(
            uucore::error::get_exit_code() != 0,
        )))
    }
}

/// Whether `name` is a variable name, or one followed by a non-empty `[subscript]`,
/// by the grammar of an assignment's name. The subscript isn't evaluated here.
fn valid_output_variable(name: &str, options: &brush_parser::ParserOptions) -> bool {
    use brush_parser::ast::{AssignmentName, AssignmentValue};
    match brush_parser::word::parse_scalar_assignment(&format!("{name}="), options) {
        Ok(assignment) if !assignment.append => {
            matches!(&assignment.value, AssignmentValue::Scalar(word) if word.value.is_empty())
                && match assignment.name {
                    AssignmentName::VariableName(_) => true,
                    AssignmentName::ArrayElementName(_, index) => !index.is_empty(),
                }
        }
        _ => false,
    }
}

fn format(format_and_args: &[String], writer: impl Write) -> Result<(), brush_core::Error> {
    match format_and_args {
        // Handle format string with arguments using uucore
        [fmt, args @ ..] => format_via_uucore(fmt, args.iter(), writer),
        // Handle case with no format string (we shouldn't be able to get here since parsing
        // fails when the format string is missing)
        [] => Err(ErrorKind::PrintfInvalidUsage("missing operand".into()).into()),
    }
}

fn format_via_uucore(
    format_string: &str,
    args: impl Iterator<Item = impl Into<OsString>>,
    mut writer: impl Write,
) -> Result<(), brush_core::Error> {
    // Convert string arguments to FormatArgument::Unparsed
    let format_args: Vec<_> = args
        .map(|s| format::FormatArgument::Unparsed(s.into()))
        .collect();

    // Parse format string once.
    let format_items = parse_format_string(format_string);

    // Wrap the format arguments.
    let mut format_args_wrapper = format::FormatArguments::new(&format_args);

    // Determine whether the format string contains any specifiers that consume arguments. If it
    // doesn't, then we must only run through it once -- even when extra arguments are provided --
    // since otherwise we'd loop forever waiting for arguments that will never be consumed. This
    // matches the behavior of other shells, which print such a format string exactly once.
    let format_consumes_args = format_items.iter().any(|item| {
        matches!(
            item,
            Item::Text(_) | Item::Uucore(format::FormatItem::Spec(_))
        )
    });

    // Keep going until we've exhausted all format arguments. Also make sure to run at least once
    // even if there's no format arguments.
    while format_args.is_empty() || !format_args_wrapper.is_exhausted() {
        // Process all format items, in order. We'll bail when we're told to stop.
        for item in &format_items {
            let item = match item {
                Item::Uucore(item) => item,
                Item::Text(spec) => {
                    if write_text(spec, &mut format_args_wrapper, &mut writer)?.is_break() {
                        return Ok(());
                    }
                    continue;
                }
                Item::Invalid => {
                    return Err(ErrorKind::PrintfInvalidUsage("invalid format".into()).into());
                }
            };

            let control_flow = item
                .write(&mut writer, &mut format_args_wrapper)
                .map_err(|e| match e {
                    // Propagate I/O errors directly so they can be handled appropriately
                    format::FormatError::IoError(io_err) => Error::from(io_err),
                    // Wrap other format errors
                    other => Error::from(ErrorKind::PrintfInvalidUsage(std::format!(
                        "printf formatting error: {other}"
                    ))),
                })?;

            if control_flow == ControlFlow::Break(()) {
                break;
            }
        }

        // If the format string doesn't consume any arguments, stop now; otherwise we'd reprocess
        // it forever since no arguments will ever be consumed.
        if !format_consumes_args {
            break;
        }

        // Start next batch if not exhausted
        if !format_args_wrapper.is_exhausted() {
            format_args_wrapper.start_next_batch();
        }

        if format_args.is_empty() {
            break;
        }
    }

    Ok(())
}

fn quote_printf_q(s: &str) -> String {
    // Like bash's, this escapes commas too, so the result is safe even inside a brace
    // expansion.
    let options = escape::QuoteOptions::builder()
        .preferred_mode(escape::QuoteMode::BackslashEscape)
        .quote_commas(true)
        .build();
    escape::quote(s, &options).into_owned()
}

/// A format item: one that uucore writes, a `%b`, `%q`, or `%Q` with its modifiers, or an
/// invalid spec, where the output stops.
enum Item {
    Uucore(format::FormatItem<format::EscapedChar>),
    Text(TextSpec),
    Invalid,
}

/// A `%b`, `%q`, or `%Q` spec. A count of `None` is a `*`, taken from the arguments.
struct TextSpec {
    conversion: u8,
    alternate: bool,
    left: bool,
    width: Option<i64>,
    precision: Option<i64>,
}

fn parse_format_string(format_string: &str) -> Vec<Item> {
    use format::{EscapedChar, FormatItem::Char, FormatItem::Spec, Spec::EscapedString};
    let mut items = vec![];
    for result in format::parse_spec_and_escape(format_string.as_bytes()) {
        let item = match result {
            Ok(Spec(spec)) if format!("{spec:?}").contains("Position") => None,
            Ok(Spec(format::Spec::QuotedString { .. })) => text_spec(b"q"),
            Ok(Spec(EscapedString { .. })) => text_spec(b"b"),
            Ok(Char(EscapedChar::End)) => Some(Item::Uucore(Char(EscapedChar::Backslash(b'c')))),
            Ok(item) => Some(Item::Uucore(item)),
            Err(format::FormatError::SpecError(spec, _)) => text_spec(&spec),
            Err(_) => None,
        };
        items.push(item.unwrap_or(Item::Invalid));
        if matches!(items.last(), Some(Item::Invalid)) {
            break;
        }
    }
    items
}

/// Parses `[flags][width][.precision]` and the conversion of a `%b`, `%q`, or `%Q` spec.
fn text_spec(spec: &[u8]) -> Option<Item> {
    let (&conversion, rest) = spec.split_last().filter(|(c, _)| b"bqQ".contains(c))?;
    let (flags, rest) = rest.split_at(rest.iter().take_while(|c| b"-+ #0".contains(c)).count());
    let text = std::str::from_utf8(rest).ok()?;
    let count = |t: &str| match t {
        "*" => Some(None),
        "" => Some(Some(0)),
        _ => t.parse().ok().map(Some),
    };
    let (width, precision) = text
        .split_once('.')
        .map_or((text, None), |(w, p)| (w, Some(p)));
    Some(Item::Text(TextSpec {
        conversion,
        alternate: flags.contains(&b'#'),
        left: flags.contains(&b'-'),
        width: count(width)?,
        precision: precision.map_or(Some(Some(-1)), count)?,
    }))
}

/// Writes the argument of a `%b`, `%q`, or `%Q` spec, as bash does.
fn write_text(
    spec: &TextSpec,
    args: &mut format::FormatArguments<'_>,
    mut writer: impl Write,
) -> Result<ControlFlow<()>, brush_core::Error> {
    let Ok(format::Spec::QuotedString { position: next }) = format::Spec::parse(&mut &b"q"[..])
    else {
        return Ok(ControlFlow::Continue(()));
    };
    let mut count = |c: Option<i64>| c.unwrap_or_else(|| args.next_i64(next));
    let width = count(spec.width);
    let limit = usize::try_from(count(spec.precision)).unwrap_or(usize::MAX);
    let arg = args.next_string(next).to_string_lossy();
    let truncate = |s: &str| s.chars().take(limit).collect::<String>();
    let quote = |s: &str| {
        if spec.alternate {
            escape::force_quote(s, escape::QuoteMode::SingleQuote)
        } else {
            quote_printf_q(s)
        }
    };
    let (text, flow) = match spec.conversion {
        b'b' => {
            let (bytes, flow) = expand_escapes(&arg)?;
            let text = match String::from_utf8(bytes) {
                Ok(text) => truncate(&text).into_bytes(),
                Err(error) => error.into_bytes().into_iter().take(limit).collect(),
            };
            (text, flow)
        }
        b'Q' => (
            quote(&truncate(&arg)).into_bytes(),
            ControlFlow::Continue(()),
        ),
        _ => (
            truncate(&quote(&arg)).into_bytes(),
            ControlFlow::Continue(()),
        ),
    };
    let fill = usize::try_from(width.unsigned_abs()).map_or(0, |w| w.saturating_sub(text.len()));
    let padding = " ".repeat(fill);
    if spec.left || width < 0 {
        writer.write_all(&text)?;
        writer.write_all(padding.as_bytes())?;
    } else {
        writer.write_all(padding.as_bytes())?;
        writer.write_all(&text)?;
    }
    Ok(flow)
}

/// Expands the escapes of a `%b` argument to bytes, which need not be UTF-8. Unlike the
/// escapes of the format, `\"` stays.
fn expand_escapes(arg: &str) -> Result<(Vec<u8>, ControlFlow<()>), brush_core::Error> {
    use format::FormatChar;
    let parts: Vec<_> = arg
        .split("\\\\")
        .map(|p| p.replace("\\\"", "\\\\\\\""))
        .collect();
    let (kept, mut out) = (parts.join("\\\\"), vec![]);
    let mut flow = ControlFlow::Continue(());
    for c in format::parse_escape_only(
        kept.as_bytes(),
        format::OctalParsing::ThreeDigits,
        format::EscapeSet::WithUnicodeAndQuote,
    ) {
        flow = c.write(&mut out)?;
        if flow.is_break() {
            break;
        }
    }
    Ok((out, flow))
}

#[cfg(test)]
#[expect(clippy::panic_in_result_fn)]
mod tests {
    use super::*;
    use anyhow::Result;

    fn sprintf_via_uucore(
        format_string: &str,
        args: impl Iterator<Item = impl Into<OsString>>,
    ) -> Result<String> {
        let mut result = vec![];
        format_via_uucore(format_string, args, &mut result)?;

        Ok(String::from_utf8(result)?)
    }

    #[test]
    fn test_basic_sprintf() -> Result<()> {
        assert_eq!(sprintf_via_uucore("%s", std::iter::once(&"xyz"))?, "xyz");
        assert_eq!(sprintf_via_uucore(r"%d\n", std::iter::once(&"1"))?, "1\n");

        Ok(())
    }

    #[test]
    fn test_sprintf_without_args() -> Result<()> {
        let empty: [&str; 0] = [];

        assert_eq!(sprintf_via_uucore("xyz", empty.iter())?, "xyz");
        assert_eq!(sprintf_via_uucore("%s|", empty.iter())?, "|");

        Ok(())
    }

    #[test]
    fn test_sprintf_with_cycles() -> Result<()> {
        assert_eq!(sprintf_via_uucore("%s|", ["x", "y"].iter())?, "x|y|");

        Ok(())
    }
}
