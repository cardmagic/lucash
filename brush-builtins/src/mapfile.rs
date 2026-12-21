use std::io::{Read, Write};

use brush_core::{ErrorKind, ExecutionExitCode, ExecutionResult, builtins, env, escape, variables};

/// Read lines from standard input into an indexed array variable.
#[derive(winnow_args::Args)]
#[arg(disable_help_short, disable_version_flag, disable_help_subcommand)]
pub(crate) struct MapFileCommand {
    /// Delimiter to use (defaults to newline).
    #[arg(short = 'd', allow_hyphen_values)]
    delimiter: Option<String>,

    /// Maximum number of entries to read (0 means no limit).
    #[arg(short = 'n', allow_hyphen_values)]
    max_count: Vec<String>,

    /// Index into array at which to start assignment.
    #[arg(short = 'O', allow_hyphen_values)]
    origin: Vec<String>,

    /// Number of initial entries to skip.
    #[arg(short = 's', allow_hyphen_values)]
    skip_count: Vec<String>,

    /// Whether or not to remove the delimiter from each read line.
    #[arg(short = 't')]
    remove_delimiter: bool,

    /// File descriptor to read from (defaults to stdin).
    #[arg(short = 'u', allow_hyphen_values)]
    fd: Vec<String>,

    /// Name of function to call for each group of lines.
    #[arg(short = 'C')]
    callback: Option<String>,

    /// Number of lines to pass the callback for each group.
    #[arg(short = 'c', allow_hyphen_values)]
    callback_group_size: Vec<String>,

    /// Name of array to read into.
    #[arg(positional, default = "MAPFILE", stop_flags)]
    array_var_name: String,

    /// Words after the array name, which are ignored.
    #[arg(positional)]
    ignored: Vec<String>,
}

/// The last value of an option, a number of 32 bits from `min`, or the message for the first
/// value that is not one. Each value is checked, so a later valid one doesn't hide an earlier
/// invalid one.
fn last_number(values: &[String], min: u32, what: &str) -> Result<Option<u32>, String> {
    values.iter().try_fold(None, |_, text| {
        match text.parse::<i64>().map(u32::try_from) {
            Ok(Ok(n)) if n >= min => Ok(Some(n)),
            _ => Err(format!("{text}: invalid {what}")),
        }
    })
}

brush_winnow_args_adapter::impl_parse_args!(MapFileCommand);

impl<SE: brush_core::ShellExtensions> builtins::Builtin<SE> for MapFileCommand {
    type Error = brush_core::Error;

    async fn execute(
        self,
        context: brush_core::ExecutionContext<'_, SE>,
    ) -> Result<brush_core::ExecutionResult, Self::Error> {
        // Every count, origin, and descriptor given is checked before reading, and the last
        // one of each is used.
        let numbers = (|| {
            Ok::<_, String>((
                last_number(&self.max_count, 0, "line count")?,
                last_number(&self.skip_count, 0, "line count")?,
                last_number(&self.origin, 0, "array origin")?,
                last_number(&self.callback_group_size, 1, "callback quantum")?,
                last_number(&self.fd, 0, "file descriptor specification")?,
            ))
        })();
        let (max_count, skip_count, origin, quantum, _) = match numbers {
            Ok(numbers) => numbers,
            Err(message) => {
                writeln!(context.stderr(), "{}: {message}", context.command_name)?;
                return Ok(ExecutionExitCode::GeneralError.into());
            }
        };

        if !env::valid_variable_name(&self.array_var_name) {
            return Err(ErrorKind::NotValidIdentifier(self.array_var_name).into());
        }

        if let Some((_, var)) = context.shell.env().get(&self.array_var_name) {
            if var.value().is_associative_array() {
                writeln!(
                    context.stderr(),
                    "{}: {}: not an indexed array",
                    context.command_name,
                    self.array_var_name
                )?;
                return Ok(ExecutionExitCode::GeneralError.into());
            }
        }

        let mut fd = brush_core::openfiles::OpenFiles::STDIN_FD;
        for text in &self.fd {
            let Ok(given) = text.parse() else {
                let command = &context.command_name;
                writeln!(
                    context.stderr(),
                    "{command}: {text}: invalid file descriptor"
                )?;
                return Ok(ExecutionExitCode::GeneralError.into());
            };
            fd = given;
            context
                .try_fd(fd)
                .ok_or_else(|| ErrorKind::BadFileDescriptor(fd))?;
        }
        let input_file = context
            .try_fd(fd)
            .ok_or_else(|| ErrorKind::BadFileDescriptor(fd))?;

        // Read!
        let counts = (
            max_count.unwrap_or(0) as usize,
            skip_count.unwrap_or(0) as usize,
        );
        let lines = self.read_lines(input_file, counts).await?;

        // Without -O, the array is cleared first. Each line is stored after the callback that
        // its group of lines runs, with the index and the text of the line.
        if origin.is_none() {
            let empty = variables::ShellValueLiteral::from(Vec::<String>::new());
            context.shell.env_mut().update_or_add(
                &self.array_var_name,
                empty,
                |_| Ok(()),
                env::EnvironmentLookup::Anywhere,
                env::EnvironmentScope::Global,
            )?;
        }
        let quantum = u64::from(quantum.unwrap_or(5000));
        for (done, value) in (1_u64..).zip(lines) {
            // Like bash, the index wraps past 32 bits.
            let index = (done - 1 + u64::from(origin.unwrap_or(0))) % (1 << 32);
            if let Some(callback) = self.callback.as_ref().filter(|_| done % quantum == 0) {
                let line = escape::force_quote(&value, escape::QuoteMode::SingleQuote);
                let source_info = context.shell.call_stack().current_pos_as_source_info();
                let command = format!("{callback} {index} {line}");
                let result = context
                    .shell
                    .run_string(command, &source_info, &context.params)
                    .await?;
                if result.is_exit() {
                    return Ok(result);
                }
            }
            context.shell.env_mut().update_or_add_array_element(
                &self.array_var_name,
                index.to_string(),
                value,
                |_| Ok(()),
                env::EnvironmentLookup::Anywhere,
                env::EnvironmentScope::Global,
            )?;
        }

        Ok(ExecutionResult::success())
    }
}

impl MapFileCommand {
    async fn read_lines(
        &self,
        mut input_file: brush_core::openfiles::OpenFile,
        (max_count, skip_count): (usize, usize),
    ) -> Result<Vec<String>, brush_core::Error> {
        let _term_mode = setup_terminal_settings(&input_file)?;

        let mut entries = vec![];
        let mut read_count = 0;
        let delimiter = match &self.delimiter {
            Some(d) if d.is_empty() => b'\0',
            Some(d) => d.as_bytes().first().copied().unwrap_or(b'\n'),
            None => b'\n',
        };

        let mut buf = [0u8; 1];

        while max_count == 0 || entries.len() < max_count {
            let mut line = vec![];
            let mut saw_delimiter = false;

            loop {
                match input_file.read(&mut buf) {
                    Ok(0) => break,                                         // End of input
                    Ok(1) if buf[0] == b'\x03' => break,                    // Ctrl+C
                    Ok(1) if buf[0] == b'\x04' && line.is_empty() => break, // Ctrl+D
                    Ok(1) => {
                        let byte = buf[0];
                        line.push(byte);
                        if byte == delimiter {
                            saw_delimiter = true;
                            break;
                        }
                    }
                    Ok(_) => unreachable!("input can only be 0, 1, or error"),
                    // Nothing to read yet, but more may come (e.g., an empty in-memory pipe
                    // on wasm whose writer, another task, hasn't finished): let it run.
                    Err(e) if e.kind() == std::io::ErrorKind::WouldBlock => {
                        tokio::task::yield_now().await;
                    }
                    Err(e) => return Err(e.into()),
                }
            }

            if line.is_empty() && !saw_delimiter {
                break;
            }

            if read_count < skip_count {
                read_count += 1;
                continue;
            }

            if self.remove_delimiter && line.ends_with(&[delimiter]) {
                line.pop();
            }

            let line_str = String::from_utf8_lossy(&line).to_string();

            entries.push(line_str);
        }

        Ok(entries)
    }
}

fn setup_terminal_settings(
    file: &brush_core::openfiles::OpenFile,
) -> Result<Option<brush_core::terminal::AutoModeGuard>, brush_core::Error> {
    let mode = brush_core::terminal::AutoModeGuard::new(file.to_owned()).ok();
    if let Some(mode) = &mode {
        let config = brush_core::terminal::Settings::builder()
            .line_input(false)
            .interrupt_signals(false)
            .build();

        mode.apply_settings(&config)?;
    }

    Ok(mode)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[tokio::test]
    async fn read_lines_waits_for_input_that_isnt_ready_yet() {
        let file = crate::not_ready::NotReadyYet::file([
            None,
            Some(b"a\nb".as_slice()),
            None,
            Some(b"\nc".as_slice()),
        ]);
        let command = MapFileCommand {
            delimiter: None,
            max_count: vec![],
            origin: vec![],
            skip_count: vec![],
            remove_delimiter: true,
            fd: vec![],
            callback: None,
            callback_group_size: vec![],
            array_var_name: "MAPFILE".to_owned(),
            ignored: vec![],
        };

        let lines = command.read_lines(file, (0, 0)).await.unwrap();
        assert_eq!(lines, ["a", "b", "c"]);
    }
}
