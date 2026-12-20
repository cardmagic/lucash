//! Facilities for configuring trap handlers.

use std::str::FromStr;
use std::{
    collections::{HashMap, HashSet},
    fmt::Display,
};

use itertools::Itertools as _;

use crate::{error, sys};

/// Type of signal that can be trapped in the shell.
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub enum TrapSignal {
    /// A system signal.
    Signal(sys::signal::Signal),
    /// The `DEBUG` trap.
    Debug,
    /// The `ERR` trap.
    Err,
    /// The `EXIT` trap.
    Exit,
    /// The `RETURN` trp.
    Return,
}

#[cfg(feature = "serde")]
impl serde::Serialize for TrapSignal {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: serde::Serializer,
    {
        serializer.serialize_str(self.as_str())
    }
}

#[cfg(feature = "serde")]
impl<'de> serde::Deserialize<'de> for TrapSignal {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: serde::Deserializer<'de>,
    {
        let s = String::deserialize(deserializer)?;
        Self::try_from(s.as_str()).map_err(serde::de::Error::custom)
    }
}

impl Display for TrapSignal {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(self.as_str())
    }
}

impl TrapSignal {
    /// Returns all possible values of [`TrapSignal`].
    pub fn iterator() -> impl Iterator<Item = Self> {
        const SIGNALS: &[TrapSignal] = &[TrapSignal::Debug, TrapSignal::Err, TrapSignal::Exit];

        let iter = itertools::chain!(
            SIGNALS.iter().copied(),
            sys::signal::Signal::iterator().map(TrapSignal::Signal)
        );

        iter
    }

    /// Converts [`TrapSignal`] into its corresponding signal name as a [`&'static str`](str)
    pub const fn as_str(self) -> &'static str {
        match self {
            Self::Signal(s) => s.as_str(),
            Self::Debug => "DEBUG",
            Self::Err => "ERR",
            Self::Exit => "EXIT",
            Self::Return => "RETURN",
        }
    }
}

/// Formats [`Iterator<Item = TrapSignal>`](TrapSignal) to the provided writer, as bash lists
/// signals: in rows of five, in order of their numbers.
///
/// # Arguments
///
/// * `f` - Any type that implements [`std::io::Write`].
/// * `it` - An iterator over the signals that will be formatted into the `f`.
pub fn format_signals(
    mut f: impl std::io::Write,
    it: impl Iterator<Item = TrapSignal>,
) -> Result<(), error::Error> {
    let signals: Vec<_> = it
        .filter_map(|s| i32::try_from(s).ok().map(|n| (s, n)))
        .sorted_by(|a, b| Ord::cmp(&a.1, &b.1))
        .collect();
    for (index, (signal, number)) in signals.iter().enumerate() {
        let end = if index % 5 == 4 { '\n' } else { '\t' };
        write!(f, "{number:2}) {signal}{end}")?;
    }
    if signals.len() % 5 != 0 {
        writeln!(f)?;
    }
    Ok(())
}

// implement s.parse::<TrapSignal>()
impl FromStr for TrapSignal {
    type Err = error::Error;
    fn from_str(s: &str) -> Result<Self, <Self as FromStr>::Err> {
        if let Ok(n) = s.parse::<i32>() {
            Self::try_from(n)
        } else {
            Self::try_from(s)
        }
    }
}

// from a signal number
impl TryFrom<i32> for TrapSignal {
    type Error = error::Error;
    fn try_from(value: i32) -> Result<Self, Self::Error> {
        // NOTE: DEBUG and ERR are real-time signals, defined based on NSIG or SIGRTMAX (is not
        // available on bsd-like systems),
        // and don't have persistent numbers across platforms, so we skip them here.
        Ok(match value {
            0 => Self::Exit,
            value => Self::Signal(
                sys::signal::Signal::try_from(value)
                    .map_err(|_| error::ErrorKind::InvalidSignal(value.to_string()))?,
            ),
        })
    }
}

// from a signal name
impl TryFrom<&str> for TrapSignal {
    type Error = error::Error;
    fn try_from(value: &str) -> Result<Self, Self::Error> {
        #[allow(unused_mut, reason = "only mutated on some platforms")]
        let mut s = value.to_ascii_uppercase();

        Ok(match s.as_str() {
            "DEBUG" => Self::Debug,
            "ERR" => Self::Err,
            "EXIT" => Self::Exit,
            "RETURN" => Self::Return,
            _ => {
                // Bash compatibility:
                // support for signal names without the `SIG` prefix, for example `HUP` -> `SIGHUP`
                if !s.starts_with("SIG") {
                    s.insert_str(0, "SIG");
                }
                sys::signal::Signal::from_str(s.as_str())
                    .map(TrapSignal::Signal)
                    .map_err(|_| error::ErrorKind::InvalidSignal(value.into()))?
            }
        })
    }
}

/// Error type used when failing to convert a `TrapSignal` to a number.
#[derive(Debug, Clone, Copy)]
pub struct TrapSignalNumberError;

impl TryFrom<TrapSignal> for i32 {
    type Error = TrapSignalNumberError;
    fn try_from(value: TrapSignal) -> Result<Self, Self::Error> {
        Ok(match value {
            TrapSignal::Signal(s) => s as Self,
            TrapSignal::Exit => 0,
            _ => return Err(TrapSignalNumberError),
        })
    }
}

/// Returns the traps that a function or a subshell doesn't inherit with `options`: `ERR`
/// without errtrace, and `DEBUG` and `RETURN` without functrace.
pub(crate) fn uninherited_traps(
    options: &crate::options::RuntimeOptions,
) -> impl Iterator<Item = TrapSignal> {
    let err = (!options.shell_functions_inherit_err_trap).then_some(TrapSignal::Err);
    let debug_and_return = (!options.shell_functions_inherit_debug_and_return_traps)
        .then_some([TrapSignal::Debug, TrapSignal::Return]);
    err.into_iter()
        .chain(debug_and_return.into_iter().flatten())
}

/// A handler for a trap signal.
#[derive(Clone, Default)]
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
pub struct TrapHandler {
    /// The source text of the command to invoke.
    pub command: String,
    /// Source information for where the trap handler was defined.
    pub source_info: crate::SourceInfo,
}

/// Configuration for trap handlers in the shell.
#[derive(Clone, Default)]
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
pub struct TrapHandlerConfig {
    /// Registered handlers for traps; maps signal type to command.
    handlers: HashMap<TrapSignal, TrapHandler>,
    /// Signals whose inherited handlers a subshell lists but doesn't run.
    #[cfg_attr(feature = "serde", serde(default))]
    inactive: HashSet<TrapSignal>,
    /// The status from before the `return` builtin that last ran, for the `RETURN` trap.
    #[cfg_attr(feature = "serde", serde(default))]
    status_before_return: u8,
    #[cfg_attr(feature = "serde", serde(skip))]
    observe_process_signals: bool,
    /// The signals that the process ignored as a non-interactive shell started. A trap
    /// doesn't change them.
    #[cfg_attr(feature = "serde", serde(skip))]
    ignored_at_start: HashSet<TrapSignal>,
    /// Whether a signal that ends the shell runs the `EXIT` trap first.
    #[cfg_attr(feature = "serde", serde(skip))]
    exit_trap_on_signal: bool,
    /// The signals that the shell ignores without a trap, while its programs don't.
    #[cfg_attr(feature = "serde", serde(skip))]
    ignored_by_shell: HashSet<TrapSignal>,
    /// Whether SIGINT without a trap ends the command line, as in an interactive shell.
    #[cfg_attr(feature = "serde", serde(skip))]
    interrupt_aborts_line: bool,
}

/// A handler that a function doesn't inherit, kept until the function returns.
pub(crate) struct HiddenHandler {
    signal: TrapSignal,
    handler: TrapHandler,
    runs: bool,
}

impl TrapHandlerConfig {
    /// Enables scoped observation of native process signals for this shell's traps.
    ///
    /// Call this from a host that owns the process's signal dispositions. Embedders
    /// that receive or route signals themselves can leave native observation disabled.
    pub const fn enable_process_signal_observation(&mut self) {
        self.observe_process_signals = true;
    }

    /// Keeps each signal that the process ignores now ignored: lists it with an empty handler,
    /// and leaves it as it is for each later trap. A non-interactive shell calls this as it
    /// starts.
    pub fn keep_ignored_signals(&mut self) {
        for signal in TrapSignal::iterator() {
            if sys::signal::is_ignored(signal) {
                self.ignored_at_start.insert(signal);
                self.handlers.insert(signal, TrapHandler::default());
            }
        }
    }

    /// Makes a signal without a trap that ends the shell run the `EXIT` trap first, as in a
    /// non-interactive shell: the process catches the signal while the shell has an `EXIT`
    /// trap. Call this as the shell starts.
    ///
    /// The process then catches SIGINT without a trap too, and it ends the shell after the
    /// `EXIT` trap, unless a program that the shell waited for handled it.
    pub fn run_exit_trap_on_signals(&mut self) -> std::io::Result<()> {
        self.exit_trap_on_signal = true;
        match TrapSignal::try_from("SIGINT") {
            Ok(interrupt) => self.update_process_signal(interrupt),
            Err(_) => Ok(()),
        }
    }

    /// Makes the shell ignore the signal named `name` while it has no trap, as bash ignores
    /// SIGQUIT, and an interactive bash SIGTERM. The programs that the shell starts don't.
    pub fn ignore_in_shell(&mut self, name: &str) -> std::io::Result<()> {
        let Ok(signal) = TrapSignal::try_from(name) else {
            return Ok(());
        };
        self.ignored_by_shell.insert(signal);
        self.update_process_signal(signal)
    }

    /// Returns whether a signal that ends the shell runs the `EXIT` trap first.
    pub(crate) const fn runs_exit_trap_on_signals(&self) -> bool {
        self.exit_trap_on_signal && self.observe_process_signals
    }

    /// Makes SIGINT without a trap end the command line that runs, as in an interactive shell:
    /// the process catches it. Call this as the shell starts.
    pub fn abort_line_on_interrupt(&mut self) -> std::io::Result<()> {
        self.interrupt_aborts_line = true;
        match TrapSignal::try_from("SIGINT") {
            Ok(interrupt) => self.update_process_signal(interrupt),
            Err(_) => Ok(()),
        }
    }

    /// Returns SIGINT while it has no trap and ends the command line that runs.
    pub(crate) fn interrupt_aborting_line(&self) -> Option<TrapSignal> {
        let interrupt = TrapSignal::try_from("SIGINT").ok()?;
        (self.interrupt_aborts_line && self.observe_process_signals && !self.handles(interrupt))
            .then_some(interrupt)
    }

    /// Returns SIGINT while it has no trap and ends the shell after its `EXIT` trap.
    pub(crate) fn interrupt_ending_shell(&self) -> Option<TrapSignal> {
        let interrupt = TrapSignal::try_from("SIGINT").ok()?;
        (self.exit_trap_on_signal && self.observe_process_signals && !self.handles(interrupt))
            .then_some(interrupt)
    }

    /// Returns whether the signal ends the shell after its `EXIT` trap: the signal has no trap,
    /// and the shell has an `EXIT` trap.
    pub(crate) fn ends_after_exit_trap(&self, signal: TrapSignal) -> bool {
        self.exit_trap_on_signal
            && self.observe_process_signals
            && sys::signal::ends_shell(signal)
            && !self.handles(signal)
            && self.runs_handler(TrapSignal::Exit)
    }

    /// Iterates over the registered handlers for trap signals.
    pub fn iter_handlers(&self) -> impl Iterator<Item = (TrapSignal, &TrapHandler)> {
        self.handlers
            .iter()
            .map(|(signal, handler)| (*signal, handler))
    }

    /// Tries to find the handler associated with the given signal.
    ///
    /// # Arguments
    ///
    /// * `signal_type` - The type of signal to get the handler for.
    pub fn get_handler(&self, signal_type: TrapSignal) -> Option<&TrapHandler> {
        self.handlers.get(&signal_type)
    }

    /// Returns whether a handler is registered for the given signal.
    pub fn handles(&self, signal_type: TrapSignal) -> bool {
        self.handlers.contains_key(&signal_type)
    }

    pub(crate) fn watch_process_signal(
        &self,
        name: &str,
    ) -> std::io::Result<Option<crate::sys::signal::ScopedSignal>> {
        if self.observe_process_signals
            && let Ok(signal) = name.parse()
            && let Some(handler) = self.get_handler(signal)
        {
            return crate::sys::signal::ScopedSignal::watch_with_disposition(
                signal,
                handler.command.is_empty(),
            );
        }
        Ok(None)
    }

    /// Makes the process catch the signal while it has a handler that runs a command, ignore it
    /// while its handler is empty, and gives it back its action otherwise.
    pub(crate) fn update_process_signal(&self, signal: TrapSignal) -> std::io::Result<()> {
        let TrapSignal::Signal(native) = signal else {
            return Ok(());
        };
        let interrupt = TrapSignal::try_from("SIGINT").is_ok_and(|interrupt| interrupt == signal);
        if !self.observe_process_signals || !(sys::signal::can_catch(signal) || interrupt) {
            return Ok(());
        }
        // A trap of SIGINT has its own handling.
        if interrupt {
            let caught = self.interrupt_ending_shell();
            return match caught.or_else(|| self.interrupt_aborting_line()) {
                Some(_) => sys::signal::catch(native),
                None => sys::signal::release(native),
            };
        }
        match self.get_handler(signal) {
            Some(handler) if handler.command.is_empty() => sys::signal::ignore(native),
            Some(_) => sys::signal::catch(native),
            None if self.ends_after_exit_trap(signal) => sys::signal::catch(native),
            None if self.ignored_by_shell.contains(&signal) => {
                sys::signal::discard_in_shell(native)
            }
            None => sys::signal::release(native),
        }
    }

    /// Returns the signals with a handler that runs a command and that the process caught since
    /// the last call, in the order of their numbers.
    pub(crate) fn caught_signals(&self) -> Vec<TrapSignal> {
        let mut signals: Vec<TrapSignal> = self
            .iter_handlers()
            .filter(|(signal, handler)| {
                !handler.command.is_empty() && sys::signal::can_catch(*signal)
            })
            .map(|(signal, _)| signal)
            .collect();
        signals.sort_by_key(|signal| i32::try_from(*signal).unwrap_or_default());
        signals
    }

    /// Returns whether a handler is registered for the given signal and runs: a subshell
    /// lists the handlers that it doesn't inherit, but doesn't run them.
    pub fn runs_handler(&self, signal_type: TrapSignal) -> bool {
        self.handles(signal_type) && !self.inactive.contains(&signal_type)
    }

    /// Keeps the handler of `signal_type`, if any, for listing only, until a new handler
    /// is registered.
    pub(crate) fn deactivate(&mut self, signal_type: TrapSignal) {
        if self.handles(signal_type) {
            self.inactive.insert(signal_type);
        }
    }

    /// Keeps the handler of each signal that runs a command for listing only, as a subshell
    /// resets the traps of the signals that it inherits. An ignored signal stays ignored.
    pub(crate) fn deactivate_caught_signals(&mut self) {
        let caught = self.handlers.iter().filter(|(signal, handler)| {
            matches!(signal, TrapSignal::Signal(_)) && !handler.command.is_empty()
        });
        let caught: Vec<TrapSignal> = caught.map(|(signal, _)| *signal).collect();
        self.inactive.extend(caught);
    }

    /// Removes the handler of `signal_type`, if any, and returns it for [`Self::restore`].
    pub(crate) fn hide(&mut self, signal_type: TrapSignal) -> Option<HiddenHandler> {
        let runs = self.runs_handler(signal_type);
        self.inactive.remove(&signal_type);
        let handler = self.handlers.remove(&signal_type)?;
        Some(HiddenHandler {
            signal: signal_type,
            handler,
            runs,
        })
    }

    /// Removes the `EXIT` handler and the handlers of caught signals, but keeps the signals
    /// that are ignored (with an empty handler).
    pub(crate) fn remove_caught_signal_handlers(&mut self) {
        self.handlers.retain(|signal, handler| match signal {
            TrapSignal::Exit => false,
            TrapSignal::Signal(_) => handler.command.is_empty(),
            TrapSignal::Debug | TrapSignal::Err | TrapSignal::Return => true,
        });
    }

    /// Records the status from before a `return` builtin, for the `RETURN` trap handler.
    pub(crate) const fn set_status_before_return(&mut self, status: u8) {
        self.status_before_return = status;
    }

    /// Returns the status from before the `return` builtin that last ran.
    pub(crate) const fn status_before_return(&self) -> u8 {
        self.status_before_return
    }

    /// Puts back a hidden handler, unless a new handler for its signal is registered.
    pub(crate) fn restore(&mut self, hidden: HiddenHandler) {
        if self.handles(hidden.signal) {
            return;
        }
        if !hidden.runs {
            self.inactive.insert(hidden.signal);
        }
        self.handlers.insert(hidden.signal, hidden.handler);
    }

    /// Registers a handler for a trap signal.
    ///
    /// # Arguments
    ///
    /// * `signal_type` - The type of signal to register a handler for.
    /// * `command` - The command to execute when the signal is trapped.
    /// * `source_info` - The source info for where the trap handler was defined.
    pub fn register_handler(
        &mut self,
        signal_type: TrapSignal,
        command: String,
        source_info: crate::SourceInfo,
    ) {
        if self.ignored_at_start.contains(&signal_type) {
            return;
        }
        self.inactive.remove(&signal_type);
        let _ = self.handlers.insert(
            signal_type,
            TrapHandler {
                command,
                source_info,
            },
        );
    }

    /// Removes handlers for a trap signal.
    ///
    /// # Arguments
    ///
    /// * `signal_type` - The type of signal to remove handlers for.
    pub fn remove_handlers(&mut self, signal_type: TrapSignal) {
        if self.ignored_at_start.contains(&signal_type) {
            return;
        }
        self.inactive.remove(&signal_type);
        self.handlers.remove(&signal_type);
    }
}

impl TrapHandlerConfig {
    /// Observes native signals with nonempty handlers during an explicit job wait.
    ///
    /// The returned function consumes one pending notification per call. Keep it
    /// alive for the wait and call it again before accepting a completed job.
    pub fn watch_wait_traps(
        &self,
    ) -> std::io::Result<Option<impl Fn() -> Option<TrapSignal> + use<>>> {
        let mut observed = Vec::new();
        if self.observe_process_signals {
            let ending = TrapSignal::iterator().filter(|signal| self.ends_after_exit_trap(*signal));
            let trapped = self
                .iter_handlers()
                .filter(|(_, handler)| !handler.command.is_empty());
            for signal in trapped.map(|(signal, _)| signal).chain(ending) {
                if crate::sys::signal::can_observe_wait_trap(signal)
                    && let Some(watch) =
                        crate::sys::signal::ScopedSignal::watch_with_disposition(signal, false)?
                {
                    observed.push(watch);
                }
            }
        }
        Ok((!observed.is_empty()).then_some(move || {
            observed
                .iter()
                .find_map(crate::sys::signal::ScopedSignal::take)
        }))
    }
}
