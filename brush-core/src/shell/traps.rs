//! Trap handling for the shell.

use crate::{ExecutionParameters, ExecutionResult, ProcessGroupPolicy, error, traps::TrapSignal};

/// How many traps of one signal can run, one in another. The signal waits for a trap to end
/// at this depth.
const MAX_SIGNAL_TRAP_DEPTH: usize = 8;

impl<SE: crate::extensions::ShellExtensions> crate::Shell<SE> {
    /// Runs any exit steps for the shell.
    ///
    /// This currently includes invoking the `EXIT` trap handler, if any. If the handler
    /// exits the shell, its exit status becomes the shell's last exit status.
    pub async fn on_exit(&mut self) -> Result<(), error::Error> {
        self.run_exit_trap().await?;
        Ok(())
    }

    /// Invokes the `EXIT` trap handler, if any. If the handler exits the shell, returns
    /// the status it exits with, having made it the shell's last exit status.
    pub(crate) async fn run_exit_trap(&mut self) -> Result<Option<u8>, error::Error> {
        if !self.traps.handles(TrapSignal::Exit) {
            return Ok(None);
        }

        let result = self
            .invoke_trap_handler(TrapSignal::Exit, &self.default_exec_params())
            .await?;

        if result.is_exit() {
            let status = result.exit_code.into();
            self.set_last_exit_status(status);
            Ok(Some(status))
        } else {
            Ok(None)
        }
    }

    /// Returns the process ID of the shell, `$BASHPID`: a subshell has one of its own.
    pub fn bash_pid(&self) -> crate::sys::process::ProcessId {
        self.subshell_process.as_ref().map_or_else(
            || crate::sys::process::ProcessId::try_from(crate::sys::process::id()).unwrap_or(0),
            crate::subshells::SubshellProcess::pid,
        )
    }

    /// Gives `$BASHPID` the process ID of the shell.
    pub(crate) fn update_bash_pid(&mut self) {
        let pid = self.bash_pid().to_string();
        let _ = self.env_mut().update_or_add(
            "BASHPID",
            crate::variables::ShellValueLiteral::Scalar(pid),
            |_| Ok(()),
            crate::env::EnvironmentLookup::Anywhere,
            crate::env::EnvironmentScope::Global,
        );
    }

    /// Acts on each signal that `kill` sent to this subshell: runs its trap, or ignores it, or
    /// ends the subshell with the status of the signal. Returns the result that ends it.
    async fn run_subshell_signals(
        &mut self,
        params: &ExecutionParameters,
    ) -> Result<Option<ExecutionResult>, error::Error> {
        while let Some(signal) = self
            .subshell_process
            .as_ref()
            .and_then(crate::subshells::SubshellProcess::take_signal)
        {
            if self.traps.runs_handler(signal) {
                if self
                    .traps
                    .get_handler(signal)
                    .is_some_and(|h| !h.command.is_empty())
                {
                    let result = self.invoke_trap_handler(signal, params).await?;
                    if !result.is_normal_flow() {
                        return Ok(Some(result));
                    }
                }
                continue;
            }
            if crate::sys::signal::ends_subshell(signal) {
                let status = i32::try_from(signal).map_or(1, |number| 128 + number);
                let mut result = ExecutionResult::new(u8::try_from(status).unwrap_or(1));
                result.next_control_flow = crate::ExecutionControlFlow::ExitShell;
                return Ok(Some(result));
            }
        }
        Ok(None)
    }

    /// Makes the shell's process catch `signal` while this shell has a trap for it that runs a
    /// command, ignore it while the trap is empty, and gives the signal back its action
    /// otherwise. A subshell leaves the process as it is.
    pub fn update_signal_action(&self, signal: TrapSignal) -> Result<(), error::Error> {
        if self.is_subshell() {
            return Ok(());
        }
        if signal == TrapSignal::Exit {
            for ending in TrapSignal::iterator().filter(|s| crate::sys::signal::ends_shell(*s)) {
                self.traps.update_process_signal(ending)?;
            }
        }
        self.traps.update_process_signal(signal)?;
        Ok(())
    }

    /// Runs the trap of each signal that the shell's process caught, once for each signal, and
    /// keeps `$?` and the pipeline statuses. A subshell runs none. Returns the result of a trap
    /// that changed the flow of control.
    pub(crate) async fn run_caught_signal_traps(
        &mut self,
        params: &ExecutionParameters,
    ) -> Result<Option<ExecutionResult>, error::Error> {
        if self.is_subshell() {
            return self.run_subshell_signals(params).await;
        }
        for signal in self.traps.caught_signals() {
            let TrapSignal::Signal(native) = signal else {
                continue;
            };
            // At the deepest level, the trap runs again here for each signal that it sends.
            while self.signal_trap_depth(signal) < MAX_SIGNAL_TRAP_DEPTH
                && crate::sys::signal::take_caught(native)
            {
                let stages = self.last_pipeline_statuses().to_vec();
                let result = self.invoke_trap_handler(signal, params).await;
                *self.last_pipeline_statuses_mut() = stages;
                let result = result?;
                if !result.is_normal_flow() {
                    return Ok(Some(result));
                }
            }
        }
        if let Some(result) = self.run_chld_traps(params).await? {
            return Ok(Some(result));
        }
        let interrupt = self.interrupt_ending_shell();
        for signal in self.signals_ending_shell().into_iter().chain(interrupt) {
            if let TrapSignal::Signal(native) = signal
                && crate::sys::signal::take_caught(native)
            {
                return self.end_for_signal(signal).await.map(Some);
            }
        }
        if let Some(TrapSignal::Signal(native)) = self.traps.interrupt_aborting_line()
            && crate::sys::signal::take_caught(native)
        {
            return Err(error::ErrorKind::InputAbortedByInterrupt.into());
        }
        Ok(None)
    }

    /// Returns SIGINT while it ends the shell after its `EXIT` trap. A subshell has none.
    fn interrupt_ending_shell(&self) -> Option<TrapSignal> {
        (!self.is_subshell())
            .then(|| self.traps.interrupt_ending_shell())
            .flatten()
    }

    /// Forgets a SIGINT that arrived while the shell waited for a program that SIGINT didn't
    /// end, given the signal that ended it: the program handled the SIGINT.
    pub(crate) fn forget_handled_interrupt(&self, signal: Option<i32>) {
        if let Some(TrapSignal::Signal(native)) = self.interrupt_ending_shell()
            && signal.is_none_or(|number| number != native as i32)
        {
            crate::sys::signal::take_caught(native);
        }
    }

    /// Waits for a command that a builtin started, as [`crate::ExecutionSpawnResult::wait`]
    /// does. A SIGINT that a program handled doesn't end the shell.
    pub async fn wait_for_started(
        &self,
        started: crate::ExecutionSpawnResult,
    ) -> Result<crate::results::ExecutionWaitResult, error::Error> {
        let program = matches!(started, crate::ExecutionSpawnResult::StartedProcess(_));
        let (result, signal) = started.wait_with_signal().await?;
        if program && matches!(result, crate::results::ExecutionWaitResult::Completed(_)) {
            self.forget_handled_interrupt(signal);
        }
        Ok(result)
    }

    /// Returns the signals that end the shell after its `EXIT` trap. A subshell has none.
    pub(crate) fn signals_ending_shell(&self) -> Vec<TrapSignal> {
        if self.is_subshell() {
            return vec![];
        }
        TrapSignal::iterator()
            .filter(|signal| self.traps.ends_after_exit_trap(*signal))
            .collect()
    }

    /// Returns the signals that end a `read` of this shell before its input comes: each signal
    /// that ends the shell, and in POSIX mode, each signal with a trap. A subshell has none.
    pub fn signals_interrupting_read(&self) -> Vec<TrapSignal> {
        let mut signals = self.signals_ending_shell();
        signals.extend(self.interrupt_ending_shell());
        if self.options().posix_mode && !self.is_subshell() {
            signals.extend(self.traps.caught_signals());
            signals.extend(TrapSignal::try_from("SIGINT").ok().filter(|interrupt| {
                (self.traps.get_handler(*interrupt)).is_some_and(|trap| !trap.command.is_empty())
            }));
        }
        signals
    }

    /// Acts on a write of a builtin that failed for a pipe without a reader, as on SIGPIPE: the
    /// write fails with status 1 after the trap of SIGPIPE, or when the shell ignores it.
    /// Otherwise a subshell ends with the status of SIGPIPE, and a non-interactive shell dies
    /// of SIGPIPE after its `EXIT` trap.
    pub(crate) async fn on_broken_pipe(&mut self) -> Result<ExecutionResult, error::Error> {
        let broken_pipe = ExecutionResult::from(crate::ExecutionExitCode::BrokenPipe);
        let Ok(pipe) = TrapSignal::try_from("SIGPIPE") else {
            return Ok(broken_pipe);
        };
        if let Some(handler) = self
            .traps
            .get_handler(pipe)
            .filter(|_| self.traps.runs_handler(pipe))
        {
            if !handler.command.is_empty() {
                let params = self.default_exec_params();
                let trap = self.invoke_trap_handler(pipe, &params).await?;
                if !trap.is_normal_flow() {
                    return Ok(trap);
                }
            }
            return Ok(ExecutionResult::general_error());
        }
        if self.is_subshell() {
            let mut result = broken_pipe;
            result.next_control_flow = crate::ExecutionControlFlow::ExitShell;
            return Ok(result);
        }
        if self.traps.runs_exit_trap_on_signals() {
            return self.end_for_signal(pipe).await;
        }
        Ok(broken_pipe)
    }

    /// Ends the shell for a signal that it caught: runs the `EXIT` trap, then the process dies
    /// of the signal.
    pub(crate) async fn end_for_signal(
        &mut self,
        signal: TrapSignal,
    ) -> Result<ExecutionResult, error::Error> {
        // The signal must not end the shell again during the trap.
        if let TrapSignal::Signal(native) = signal {
            crate::sys::signal::take_caught(native);
        }
        self.run_exit_trap().await?;
        crate::sys::signal::end_process(signal)?;
        let status = i32::try_from(signal).map_or(1, |number| 128 + number);
        let mut result = ExecutionResult::new(u8::try_from(status).unwrap_or(1));
        result.next_control_flow = crate::ExecutionControlFlow::ExitShell;
        Ok(result)
    }

    /// Runs the `CHLD` trap once for each child of the shell that ended. A child that ends
    /// during the trap doesn't run it again.
    async fn run_chld_traps(
        &mut self,
        params: &ExecutionParameters,
    ) -> Result<Option<ExecutionResult>, error::Error> {
        let ended = self.jobs.take_ended_children();
        let Ok(chld) = TrapSignal::try_from("SIGCHLD") else {
            return Ok(None);
        };
        let runs = self
            .traps
            .get_handler(chld)
            .is_some_and(|handler| !handler.command.is_empty());
        if !runs || self.call_stack().is_trap_signal_active(chld) {
            return Ok(None);
        }
        for _ in 0..ended {
            let result = self.invoke_trap_handler(chld, params).await?;
            self.jobs.take_ended_children();
            if !result.is_normal_flow() {
                return Ok(Some(result));
            }
        }
        Ok(None)
    }

    /// Returns how many traps of `signal` are running, one in another.
    fn signal_trap_depth(&self, signal: TrapSignal) -> usize {
        self.call_stack()
            .iter()
            .filter(|frame| {
                matches!(frame.frame_type, crate::callstack::FrameType::TrapHandler(s) if s == signal)
            })
            .count()
    }

    /// Watches the signals that end an explicit job wait, as
    /// [`crate::traps::TrapHandlerConfig::watch_wait_traps`] does. In POSIX mode, a child
    /// that ends while the shell has a `CHLD` trap ends it too.
    pub fn watch_wait_signals(
        &self,
    ) -> std::io::Result<Option<impl Fn() -> Option<TrapSignal> + use<SE>>> {
        let traps = self.traps.watch_wait_traps()?;
        let chld = TrapSignal::try_from("SIGCHLD").ok().filter(|chld| {
            self.options().posix_mode
                && self
                    .traps
                    .get_handler(*chld)
                    .is_some_and(|handler| !handler.command.is_empty())
        });
        let ended = chld.map(|chld| (chld, self.jobs.ended_children()));
        if traps.is_none() && ended.is_none() {
            return Ok(None);
        }
        Ok(Some(move || {
            traps.as_ref().and_then(|pending| pending()).or_else(|| {
                let (chld, ended) = ended.as_ref()?;
                (ended.load(std::sync::atomic::Ordering::Acquire) > 0).then_some(*chld)
            })
        }))
    }

    /// Runs the trap for a signal that interrupted an explicit job wait.
    ///
    /// The trap sees the interrupted status. If it returns normally the wait
    /// keeps that status, while an explicit control flow change takes effect.
    pub async fn finish_interrupted_wait(
        &mut self,
        signal: TrapSignal,
        params: &ExecutionParameters,
    ) -> Result<ExecutionResult, error::Error> {
        let status = i32::try_from(signal)
            .ok()
            .and_then(|number| u8::try_from(128 + number).ok())
            .ok_or_else(|| error::ErrorKind::InvalidSignal(signal.to_string()))?;
        if self.traps.ends_after_exit_trap(signal) {
            return self.end_for_signal(signal).await;
        }
        if signal.as_str() == "SIGCHLD" {
            self.jobs.take_ended_child();
        }
        self.set_last_exit_status(status);
        let stages = std::mem::replace(self.last_pipeline_statuses_mut(), vec![status]);
        let result = self.invoke_trap_handler(signal, params).await;
        *self.last_pipeline_statuses_mut() = stages;
        let result = result?;
        if result.is_normal_flow() {
            Ok(ExecutionResult::new(status))
        } else {
            Ok(result)
        }
    }

    /// Ends a subshell with its body's `result`: invokes the `EXIT` trap handler that the
    /// subshell set, if any, with `params`. An `exit` in the handler gives the subshell its
    /// status.
    pub(crate) async fn run_subshell_exit_trap(
        &mut self,
        result: Result<ExecutionResult, error::Error>,
        params: &ExecutionParameters,
    ) -> Result<ExecutionResult, error::Error> {
        if !self.traps.runs_handler(TrapSignal::Exit) {
            return result;
        }
        // Like bash, an error that ends the subshell is shown before the handler runs.
        let result = result.unwrap_or_else(|err| {
            let _ = self.display_error(&mut params.stderr(self), &err);
            err.into_result(self)
        });

        self.set_last_exit_status(result.exit_code.into());
        let trap_result = self.invoke_trap_handler(TrapSignal::Exit, params).await?;
        Ok(if trap_result.is_exit() {
            trap_result
        } else {
            result
        })
    }

    /// With extdebug, returns the result that takes the place of a command whose `DEBUG` trap
    /// handler ended with `debug_result`: a status of 2 in a function or a sourced script
    /// returns from it, and any other failure skips the command.
    pub(crate) fn result_of_debug_trap_status(
        &self,
        debug_result: &ExecutionResult,
    ) -> Option<ExecutionResult> {
        if !self.options().enable_debugger || debug_result.is_success() {
            return None;
        }

        let status: u8 = debug_result.exit_code.into();
        if status == 2 && (self.in_function() || self.in_sourced_script()) {
            let mut result = ExecutionResult::new(status);
            result.next_control_flow = crate::ExecutionControlFlow::ReturnFromFunctionOrScript;
            return Some(result);
        }

        Some(ExecutionResult::success())
    }

    /// Invokes the `RETURN` trap handler, if any, as a function or a sourced script ends
    /// with `result`. An `exit` in the handler takes the place of the result. A `result` that
    /// ends the shell runs no handler.
    pub(crate) async fn run_return_trap(
        &mut self,
        result: ExecutionResult,
        params: &ExecutionParameters,
    ) -> Result<ExecutionResult, error::Error> {
        if result.is_exit() || !self.traps.runs_handler(TrapSignal::Return) {
            return Ok(result);
        }

        // The handler sees the status from before a `return` that ended the function.
        if matches!(
            result.next_control_flow,
            crate::ExecutionControlFlow::ReturnFromFunctionOrScript
        ) {
            self.set_last_exit_status(self.traps.status_before_return());
        }

        let trap_result = self.invoke_trap_handler(TrapSignal::Return, params).await?;
        Ok(if trap_result.is_exit() {
            trap_result
        } else {
            result
        })
    }

    /// Runs the steps before a command, as [`Self::before_command`] does, and returns the result
    /// that takes the place of the command: that of an `exit` in the `DEBUG` trap handler, or
    /// with extdebug, a status that skips the command.
    pub(crate) async fn result_before_command(
        &mut self,
        text: String,
        params: &ExecutionParameters,
    ) -> Option<ExecutionResult> {
        let debug_result = self.before_command(text, params).await.ok()?;
        if debug_result.is_exit() {
            return Some(debug_result);
        }
        self.result_of_debug_trap_status(&debug_result)
    }

    /// Runs the steps before a command: sets `BASH_COMMAND` to the command's `text`, then
    /// invokes the `DEBUG` trap handler, if any. A trap handler, and each
    /// command that it runs, keeps the `BASH_COMMAND` of the command that ran the trap.
    pub(crate) async fn before_command(
        &mut self,
        text: String,
        params: &ExecutionParameters,
    ) -> Result<ExecutionResult, error::Error> {
        self.sync_globignore();
        let in_trap_handler = self
            .call_stack()
            .iter()
            .any(|frame| frame.frame_type.is_trap_handler());

        if !in_trap_handler {
            self.env_mut().update_or_add(
                "BASH_COMMAND",
                crate::variables::ShellValueLiteral::Scalar(text),
                |_| Ok(()),
                crate::env::EnvironmentLookup::Anywhere,
                crate::env::EnvironmentScope::Global,
            )?;
        }

        if !self.traps.handles(TrapSignal::Debug) {
            return Ok(ExecutionResult::success());
        }

        self.invoke_trap_handler(TrapSignal::Debug, params).await
    }

    /// Invokes the handler registered for `signal`, if any.
    ///
    /// Behavior varies by signal type:
    ///
    /// * **Per-signal recursion guard** — each trap guards against its own self-recursion, but
    ///   different traps *can* fire from within each other's handlers (matching bash semantics).
    ///
    /// * **Inheritance** — in functions and subshells, some traps are only inherited when the
    ///   corresponding shell option is enabled (e.g. `errtrace` / `set -E` for `ERR`, `functrace` /
    ///   `set -T` for `DEBUG`/`RETURN`).
    ///
    /// * **`$?` preservation** — `last_exit_status` is saved before and restored after the handler
    ///   runs so the trap does not clobber the status that triggered it.
    ///
    /// # Arguments
    ///
    /// * `signal`: Signal to run handler for.
    ///
    /// * `params`: Execution parameters to use for handler.
    pub(crate) async fn invoke_trap_handler(
        &mut self,
        signal: TrapSignal,
        params: &ExecutionParameters,
    ) -> Result<ExecutionResult, error::Error> {
        // Per-signal self-recursion guard: don't re-enter a trap that is
        // already being handled. Different traps *can* fire from each
        // other's handlers (e.g. ERR inside EXIT, EXIT inside ERR).
        // The trap of a signal runs again for the signal arriving during it.
        if !matches!(signal, TrapSignal::Signal(_))
            && self.call_stack().is_trap_signal_active(signal)
        {
            return Ok(ExecutionResult::success());
        }

        // Don't fire traps that have been explicitly suppressed (e.g. DEBUG
        // during programmable completion).
        if self.call_stack().is_trap_delivery_suppressed() {
            return Ok(ExecutionResult::success());
        }

        // A subshell doesn't run a handler that it lists but doesn't inherit.
        if !self.traps.runs_handler(signal) {
            return Ok(ExecutionResult::success());
        }

        let Some(mut handler) = self.traps.get_handler(signal).cloned() else {
            return Ok(ExecutionResult::success());
        };

        // LINENO in the handler counts from the line of the command that ran the trap, or
        // from 1 for a trap that doesn't come from a command.
        let first_line = match signal {
            TrapSignal::Debug | TrapSignal::Err | TrapSignal::Return => self
                .call_stack()
                .current_frame()
                .and_then(|frame| frame.current_line()),
            TrapSignal::Exit | TrapSignal::Signal(_) => None,
        };
        handler.source_info.start = Some(std::sync::Arc::new(crate::SourcePosition {
            line: first_line.unwrap_or(1),
            column: 1,
            byte_offset: 0,
        }));

        let mut params = params.clone();
        params.set_process_group_policy(ProcessGroupPolicy::SameProcessGroup);

        // The guard leaves the handler, restoring `$?`, once this finishes -- or is cancelled.
        // The handler leaves the pipeline statuses as it found them too.
        let stages = self.last_pipeline_statuses().to_vec();
        let result = self
            .enter_trap_handler(signal, Some(&handler))
            .run_string(&handler.command, &handler.source_info, &params)
            .await;
        *self.last_pipeline_statuses_mut() = stages;
        result
    }
}
