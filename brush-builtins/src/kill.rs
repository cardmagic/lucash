use std::io::Write;

use brush_core::traps::TrapSignal;
use brush_core::{ExecutionExitCode, ExecutionResult, builtins, sys};

/// Signal a job or process.
#[derive(winnow_args::Args)]
#[arg(disable_help_short, disable_version_flag, disable_help_subcommand)]
pub(crate) struct KillCommand {
    /// The options, then the processes or job specs to signal. `-s SIGSPEC`, `-n SIGNUM`, or
    /// `-SIGSPEC` names the signal; `-l` or `-L` looks up signals, or lists them all.
    #[arg(positional)]
    args: Vec<String>,
}

brush_winnow_args_adapter::impl_parse_args!(
    KillCommand,
    parse =
        |invocation| crate::loop_count::take_words::<Self>(invocation).map(|args| Self { args })
);

/// The options of a `kill`, and the words after them.
struct Options<'a> {
    signal: Option<&'a str>,
    list_signals: bool,
    operands: &'a [String],
}

/// Reads the options as bash does: `-s`, `-n`, `-l`, `-L`, and `--` anywhere among them, and
/// `-SIGSPEC` until a signal is named. After that, another word with a `-` is an operand.
fn read_options(args: &[String]) -> Result<Options<'_>, String> {
    let mut options = Options {
        signal: None,
        list_signals: false,
        operands: args,
    };
    while let [word, rest @ ..] = options.operands {
        let Some(option) = word.strip_prefix('-') else {
            break;
        };
        let attached = attached_signal(option);
        if options.signal.is_some()
            && attached.is_none()
            && !matches!(option, "-" | "l" | "L" | "s" | "n")
        {
            break;
        }
        options.operands = rest;
        if option == "-" {
            break;
        } else if matches!(option, "l" | "L") {
            options.list_signals = true;
        } else if matches!(option, "s" | "n") {
            let [spec, after @ ..] = rest else {
                return Err(format!("{word}: option requires an argument"));
            };
            options.signal = Some(spec);
            options.operands = after;
        } else {
            options.signal = Some(attached.unwrap_or(option));
        }
    }
    Ok(options)
}

/// Returns the signal of `-sNAME` or `-nNUMBER`, given without the `-`.
fn attached_signal(option: &str) -> Option<&str> {
    if let Some(name) = option.strip_prefix('s') {
        return (name.parse::<i32>().is_err() && name.parse::<TrapSignal>().is_ok())
            .then_some(name);
    }
    let number = option.strip_prefix('n')?;
    number.parse::<i32>().is_ok().then_some(number)
}

impl<SE: brush_core::ShellExtensions> builtins::Builtin<SE> for KillCommand {
    type Error = brush_core::Error;

    async fn execute(
        self,
        context: brush_core::ExecutionContext<'_, SE>,
    ) -> Result<brush_core::ExecutionResult, Self::Error> {
        let options = match read_options(&self.args) {
            Ok(options) => options,
            Err(message) => {
                writeln!(context.stderr(), "{}: {message}", context.command_name)?;
                return Ok(ExecutionResult::general_error());
            }
        };

        // With -l, the remaining args are signals (or exit statuses) to look up.
        if options.list_signals {
            return print_signals(&context, options.operands);
        }

        let signal = match options.signal.map(str::parse::<TrapSignal>) {
            None => Some(TrapSignal::Signal(nix::sys::signal::Signal::SIGTERM)),
            Some(Ok(TrapSignal::Exit)) => None,
            Some(Ok(signal)) => Some(signal),
            Some(Err(_)) => {
                writeln!(
                    context.stderr(),
                    "{}: {}: invalid signal specification",
                    context.command_name,
                    options.signal.unwrap_or_default()
                )?;
                return Ok(ExecutionResult::general_error());
            }
        };

        if options.operands.is_empty() {
            writeln!(context.stderr(), "{}: invalid usage", context.command_name)?;
            return Ok(ExecutionExitCode::InvalidUsage.into());
        }

        let mut result = ExecutionResult::general_error();
        for operand in options.operands {
            match send_signal(context.shell, operand, signal) {
                Ok(()) => result = ExecutionResult::success(),
                Err(message) => writeln!(context.stderr(), "{}: {message}", context.command_name)?,
            }
        }
        Ok(result)
    }
}

/// Sends the signal (or, for `None`, signal 0) to the job or process that the operand names.
fn send_signal(
    shell: &mut brush_core::Shell<impl brush_core::ShellExtensions>,
    operand: &str,
    signal: Option<TrapSignal>,
) -> Result<(), String> {
    if operand.starts_with('%') {
        let Some(job) = shell.jobs_mut().resolve_job_spec(operand) else {
            return Err(format!("{operand}: no such job"));
        };
        let sent = match signal {
            Some(signal) => job.kill(signal),
            None => job
                .note_final_status()
                .and_then(|()| job.check_signalable()),
        };
        return sent.map_err(|error| error.to_string());
    }

    let Ok(pid) = operand.parse() else {
        return Err(format!("`{operand}': not a pid or valid job spec"));
    };
    // A subshell runs in the shell's process, with a process ID of its own. A signal to the
    // process group reaches each subshell, and the processes of the group.
    if brush_core::subshells::send(pid, signal) && pid != 0 {
        return Ok(());
    }
    let job_id = shell
        .jobs()
        .jobs
        .iter()
        .find(|job| job.pid() == Some(pid))
        .map(|job| job.id);
    if let Some(id) = job_id {
        return send_signal(shell, &format!("%{id}"), signal);
    }
    let sent = signal.map_or_else(
        || sys::signal::check_signalable(pid),
        |signal| sys::signal::kill_process(pid, signal),
    );
    sent.map_err(|error| format!("({pid}) - {error}"))
}

fn print_signals(
    context: &brush_core::ExecutionContext<'_, impl brush_core::ShellExtensions>,
    signals: &[String],
) -> Result<ExecutionResult, brush_core::Error> {
    let mut exit_code = ExecutionResult::success();
    if !signals.is_empty() {
        for s in signals {
            // If the user gives us a code, we print the name; if they give a name, we print its
            // code.
            enum PrintSignal {
                Name(&'static str),
                Num(i32),
            }

            let signal = if let Ok(mut n) = s.parse::<i32>() {
                // Like bash, take a number above 128 as the exit status of a command
                // that a signal ended, and look up that signal.
                if n > 128 {
                    n -= 128;
                }

                // bash compatibility. `SIGHUP` -> `HUP`
                TrapSignal::try_from(n)
                    .map(|s| {
                        PrintSignal::Name(s.as_str().strip_prefix("SIG").unwrap_or(s.as_str()))
                    })
                    // Report the operand as given, not the number left after taking off 128.
                    .map_err(|_| brush_core::ErrorKind::InvalidSignal(s.clone()).into())
            } else {
                TrapSignal::try_from(s.as_str()).map(|sig| {
                    i32::try_from(sig).map_or(PrintSignal::Name(sig.as_str()), PrintSignal::Num)
                })
            };

            match signal {
                Ok(PrintSignal::Num(n)) => {
                    writeln!(context.stdout(), "{n}")?;
                }
                Ok(PrintSignal::Name(s)) => {
                    writeln!(context.stdout(), "{s}")?;
                }
                Err(e) => {
                    writeln!(context.stderr(), "{e}")?;
                    exit_code = ExecutionResult::general_error();
                }
            }
        }
    } else {
        return brush_core::traps::format_signals(
            context.stdout(),
            TrapSignal::iterator().filter(|s| !matches!(s, TrapSignal::Exit)),
        )
        .map(|()| ExecutionResult::success());
    }

    Ok(exit_code)
}
