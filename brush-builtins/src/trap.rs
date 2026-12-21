use std::io::Write;

use brush_core::traps::TrapSignal;
use brush_core::{ExecutionResult, builtins};

/// Manage signal traps.
#[derive(winnow_args::Args)]
#[arg(disable_help_short, disable_version_flag, disable_help_subcommand)]
pub(crate) struct TrapCommand {
    /// List all signal names.
    #[arg(short = 'l')]
    list_signals: bool,

    /// Print registered trap commands.
    #[arg(short = 'p')]
    print_trap_commands: bool,

    /// Print the action of each given signal alone.
    #[arg(short = 'P')]
    print_actions: bool,

    #[arg(positional, double_dash = "automatic")]
    args: Vec<String>,
}

brush_winnow_args_adapter::impl_parse_args!(TrapCommand);

impl<SE: brush_core::ShellExtensions> builtins::Builtin<SE> for TrapCommand {
    type Error = brush_core::Error;

    async fn execute(
        self,
        mut context: brush_core::ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, Self::Error> {
        if self.list_signals {
            Self::list_signals(context.stdout()).map(|()| ExecutionResult::success())
        } else if self.print_actions {
            self.display_actions(&context)
        } else if self.print_trap_commands || self.args.is_empty() {
            if !self.args.is_empty() {
                return Self::for_each_signal(&context, &self.args, |signal| {
                    Self::display_handlers_for(&context, signal)
                });
            } else {
                Self::display_all_handlers(&context)?;
            }
            Ok(ExecutionResult::success())
        } else {
            // A single argument is a signal whose handlers are removed, as are
            // the signals after a leading "-"; otherwise the first argument is
            // the handler for the signals after it.
            let (handler, signals) = match self.args.as_slice() {
                [first, rest @ ..] if !rest.is_empty() => {
                    (Some(first.as_str()).filter(|h| *h != "-"), rest)
                }
                all => (None, all),
            };

            // An invalid signal is reported and fails the command, but the
            // valid ones around it are still updated.
            let mut result = ExecutionResult::success();
            for signal in signals {
                match signal.parse() {
                    Ok(signal) => {
                        match handler {
                            Some(handler) => {
                                Self::register_handler(&mut context, [signal], handler);
                            }
                            None => Self::remove_all_handlers(&mut context, signal),
                        }
                        context.shell.update_signal_action(signal)?;
                    }
                    Err(e) => {
                        writeln!(context.stderr(), "{}: {e}", context.command_name)?;
                        result = ExecutionResult::general_error();
                    }
                }
            }
            Ok(result)
        }
    }
}

impl TrapCommand {
    /// Lists the signals in a table of five columns, as `number) name`.
    fn list_signals(mut output: impl Write) -> Result<(), brush_core::Error> {
        let mut signals: Vec<(i32, TrapSignal)> = TrapSignal::iterator()
            .filter_map(|signal| Some((i32::try_from(signal).ok()?, signal)))
            .filter(|(number, _)| *number > 0)
            .collect();
        signals.sort_by_key(|(number, _)| *number);

        for (index, (number, signal)) in signals.iter().enumerate() {
            let separator = if (index + 1).is_multiple_of(5) {
                '\n'
            } else {
                '\t'
            };
            write!(output, "{number:>2}) {signal}{separator}")?;
        }
        if !signals.len().is_multiple_of(5) {
            writeln!(output)?;
        }
        Ok(())
    }

    /// Prints the action of each signal in the arguments that has a handler.
    fn display_actions(
        &self,
        context: &brush_core::ExecutionContext<'_, impl brush_core::ShellExtensions>,
    ) -> Result<ExecutionResult, brush_core::Error> {
        if self.args.is_empty() {
            writeln!(
                context.stderr(),
                "{}: -P requires at least one signal name",
                context.command_name
            )?;
            return Ok(ExecutionResult::new(2));
        }

        Self::for_each_signal(context, &self.args, |signal| {
            if let Some(handler) = context.shell.traps().get_handler(signal) {
                writeln!(context.stdout(), "{}", handler.command)?;
            }
            Ok(())
        })
    }

    /// Calls `act` for each signal of `names`. An invalid name is reported and fails the
    /// command, but the valid names around it still count, as in bash.
    fn for_each_signal(
        context: &brush_core::ExecutionContext<'_, impl brush_core::ShellExtensions>,
        names: &[String],
        mut act: impl FnMut(TrapSignal) -> Result<(), brush_core::Error>,
    ) -> Result<ExecutionResult, brush_core::Error> {
        let mut result = ExecutionResult::success();
        for name in names {
            match name.parse() {
                Ok(signal) => act(signal)?,
                Err(e) => {
                    writeln!(context.stderr(), "{}: {e}", context.command_name)?;
                    result = ExecutionResult::general_error();
                }
            }
        }
        Ok(result)
    }

    fn display_all_handlers(
        context: &brush_core::ExecutionContext<'_, impl brush_core::ShellExtensions>,
    ) -> Result<(), brush_core::Error> {
        for (signal, _) in context.shell.traps().iter_handlers() {
            Self::display_handlers_for(context, signal)?;
        }
        Ok(())
    }

    fn display_handlers_for(
        context: &brush_core::ExecutionContext<'_, impl brush_core::ShellExtensions>,
        signal_type: TrapSignal,
    ) -> Result<(), brush_core::Error> {
        if let Some(handler) = context.shell.traps().get_handler(signal_type) {
            let quoted = handler.command.replace('\'', r"'\''");
            writeln!(context.stdout(), "trap -- '{quoted}' {signal_type}")?;
        }
        Ok(())
    }

    fn remove_all_handlers(
        context: &mut brush_core::ExecutionContext<'_, impl brush_core::ShellExtensions>,
        signal: TrapSignal,
    ) {
        context.shell.traps_mut().remove_handlers(signal);
    }

    fn register_handler<I>(
        context: &mut brush_core::ExecutionContext<'_, impl brush_core::ShellExtensions>,
        signals: I,
        handler: &str,
    ) where
        I: IntoIterator<Item = TrapSignal>,
    {
        // Our new source context is relative to the current position.
        // TODO(source-info): Provide the location of the specific token that makes up
        // `self.args[0]`.
        let source_info = context.shell.call_stack().current_pos_as_source_info();

        for signal in signals {
            context.shell.traps_mut().register_handler(
                signal,
                handler.to_owned(),
                source_info.clone(),
            );
        }
    }
}
