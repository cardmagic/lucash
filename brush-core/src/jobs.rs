//! Job management

use std::borrow::Cow;
use std::collections::VecDeque;
use std::fmt::Display;
use std::sync::PoisonError;

use futures::FutureExt;

use crate::ExecutionExitCode;
use crate::ExecutionResult;
use crate::error;
use crate::processes;
use crate::sys;
use crate::tasks;
use crate::trace_categories;
use crate::traps;

pub(crate) type JobResult = (Job, Result<ExecutionResult, error::Error>);

/// The running programs of a job in the background.
pub(crate) type JobProcesses = std::sync::Arc<JobPrograms>;

/// The running programs of a job in the background, and their status while they're stopped.
#[derive(Default)]
pub(crate) struct JobPrograms {
    /// The process IDs of the running programs.
    pub(crate) running: std::sync::Mutex<Vec<sys::process::ProcessId>>,
    /// The signal that ended the job before it ran a program, which a program that starts later
    /// gets.
    pub(crate) ended_by: std::sync::OnceLock<traps::TrapSignal>,
    stop: tokio::sync::watch::Sender<Option<ExecutionExitCode>>,
}

impl JobPrograms {
    /// Records that a program of the job stopped, with the given status.
    pub(crate) fn stopped(&self, status: ExecutionExitCode) {
        self.stop.send_replace(Some(status));
    }

    /// Returns the status of the programs while they're stopped.
    fn stop_status(&self) -> Option<ExecutionExitCode> {
        *self.stop.borrow()
    }

    /// Waits until the programs stop, and returns their status.
    async fn next_stop(&self) -> ExecutionResult {
        let mut stops = self.stop.subscribe();
        let status = stops.wait_for(Option::is_some).await.map(|status| *status);
        status.ok().flatten().unwrap_or_default().into()
    }

    /// Continues the stopped programs, with each of their process groups.
    fn continue_all(&self) {
        self.stop.send_replace(None);
        for pid in self
            .running
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .iter()
        {
            let _ = sys::signal::continue_process_group(*pid)
                .or_else(|_| sys::signal::continue_process(*pid));
        }
    }
}

/// The first ID of the shell's own that a job with no process gets for `$!`. It is above the
/// highest process ID of each system, so that no process has one.
const FIRST_OWN_PID: sys::process::ProcessId = 1 << 22;

/// Manages the jobs that are currently managed by the shell.
#[derive(Default)]
pub struct JobManager {
    /// The jobs that are currently managed by the shell.
    pub jobs: Vec<Job>,

    /// The number of IDs of the shell's own that jobs got.
    own_pids: sys::process::ProcessId,

    /// The process ID of the last job started in the background: `$!`.
    last_background_pid: Option<sys::process::ProcessId>,

    /// The process IDs and statuses of the ended jobs that `wait` returned.
    waited: Vec<(sys::process::ProcessId, ExecutionExitCode)>,

    /// How many children of the shell ended since the `CHLD` trap last looked: programs,
    /// subshells, substitutions, pipeline stages, and jobs, each of which a child process of
    /// bash runs.
    ended_children: std::sync::Arc<std::sync::atomic::AtomicUsize>,

    /// Whether the shell leaves a program that a signal ends unreported, as the shell of a
    /// command or process substitution does.
    pub(crate) unreported_signals: bool,

    /// The name and file descriptors of each coprocess that `wait` returned.
    pub(crate) waited_coprocesses: Vec<(String, [crate::ShellFd; 2])>,
}

/// Represents a task that is part of a job.
pub enum JobTask {
    /// An external process.
    External(processes::ChildProcess),
    /// An internal asynchronous task.
    Internal(tasks::TaskHandle<Result<ExecutionResult, error::Error>>),
}

/// Represents the result of waiting on a job task.
pub enum JobTaskWaitResult {
    /// The task has completed.
    Completed(ExecutionResult),
    /// The task was stopped, with the given status.
    Stopped(ExecutionResult),
}

impl JobTask {
    /// Returns whether the task is an external process.
    pub const fn is_external(&self) -> bool {
        matches!(self, Self::External(_))
    }

    /// Waits for the task to complete. Returns the result of the wait.
    pub async fn wait(&mut self) -> Result<JobTaskWaitResult, error::Error> {
        match self {
            Self::External(process) => {
                let wait_result = process.wait().await?;
                match wait_result {
                    processes::ProcessWaitResult::Completed(result) => {
                        Ok(JobTaskWaitResult::Completed(result))
                    }
                    processes::ProcessWaitResult::Stopped => {
                        Ok(JobTaskWaitResult::Stopped(process.stopped_result()))
                    }
                }
            }
            Self::Internal(handle) => Ok(JobTaskWaitResult::Completed(handle.await??)),
        }
    }

    /// Polls the task for completion. Returns `Some(result)` if the task has completed,
    /// or `None` if it is still running. The result is the execution result of the task.
    /// Behaves in a best-effort manner; if an internal error occurs during polling,
    /// it will return `None`.
    fn poll(&mut self) -> Option<Result<ExecutionResult, error::Error>> {
        match self {
            Self::External(process) => process.poll(),
            Self::Internal(handle) => {
                let checkable_handle = handle;
                checkable_handle.now_or_never().and_then(|r| r.ok())
            }
        }
    }
}

impl JobManager {
    /// Returns a new job manager.
    pub fn new() -> Self {
        Self::default()
    }

    /// Counts a child of the shell that ended, for the `CHLD` trap.
    pub(crate) fn child_ended(&self) {
        self.ended_children
            .fetch_add(1, std::sync::atomic::Ordering::AcqRel);
    }

    /// Returns the count of ended children that a job counts on when it ends.
    pub(crate) fn ended_children(&self) -> std::sync::Arc<std::sync::atomic::AtomicUsize> {
        self.ended_children.clone()
    }

    /// Takes one ended child, whose `CHLD` trap ran.
    pub(crate) fn take_ended_child(&self) {
        // Only the shell takes from the count, so it stays above 0 until this subtracts.
        if self
            .ended_children
            .load(std::sync::atomic::Ordering::Acquire)
            > 0
        {
            self.ended_children
                .fetch_sub(1, std::sync::atomic::Ordering::AcqRel);
        }
    }

    /// Returns how many children ended since the last call.
    pub(crate) fn take_ended_children(&self) -> usize {
        self.ended_children
            .swap(0, std::sync::atomic::Ordering::AcqRel)
    }

    /// Adds a job to the job manager and marks it as the current job;
    /// returns an immutable reference to the job.
    ///
    /// # Arguments
    ///
    /// * `job` - The job to add.
    #[allow(
        clippy::missing_panics_doc,
        reason = "push() guarantees the vector length is >= 1"
    )]
    pub fn add_as_current(&mut self, mut job: Job) -> &Job {
        for j in &mut self.jobs {
            if matches!(j.annotation, JobAnnotation::Current) {
                j.annotation = JobAnnotation::Previous;
                break;
            }
        }

        job.id = self.jobs.iter().map(|j| j.id).max().unwrap_or(0) + 1;
        job.annotation = JobAnnotation::Current;
        self.jobs.push(job);

        #[allow(clippy::unwrap_used, reason = "we just pushed an element")]
        self.jobs.last().unwrap()
    }

    /// Adds a job started in the background, as `add_as_current` does, and makes its process
    /// ID the one that `$!` gives. A job with no process of its own gets an ID of the shell's
    /// own, which `wait` and `kill` take.
    pub(crate) fn add_background(&mut self, mut job: Job) -> &Job {
        self.own_pids += 1;
        job.own_pid = Some(FIRST_OWN_PID + self.own_pids);
        self.last_background_pid = job.pid();
        self.add_as_current(job)
    }

    /// Returns a copy of the jobs, with no tasks to wait for, for the copy of the shell that runs
    /// a builtin of a pipeline stage or a command substitution to list, as bash's copy does.
    pub(crate) fn copy_for_listing(&self) -> Self {
        let copy = |job: &Job| Job {
            id: job.id,
            annotation: job.annotation.clone(),
            own_pid: job.pid(),
            listing_copy: true,
            ..Job::new([], job.command_line.clone(), job.state.clone())
        };
        let jobs = self.jobs.iter().map(copy).collect();
        Self {
            jobs,
            ..self.for_subshell()
        }
    }

    /// Returns the jobs of a subshell, which has none of its own yet but keeps the `$!` of its
    /// parent, and gives its jobs process IDs after those of its parent's jobs.
    pub(crate) fn for_subshell(&self) -> Self {
        Self {
            last_background_pid: self.last_background_pid,
            own_pids: self.own_pids,
            ..Self::default()
        }
    }

    /// Returns the process ID of the last job started in the background: `$!`.
    pub const fn last_background_pid(&self) -> Option<sys::process::ProcessId> {
        self.last_background_pid
    }

    /// Stops managing the job with the given ID if it has ended, and keeps its status for a
    /// later `wait` on its process ID, as bash does. Returns whether the job had ended.
    ///
    /// # Arguments
    ///
    /// * `id` - The ID of the job.
    /// * `exit_code` - The status of the job.
    pub fn remove_ended(&mut self, id: usize, exit_code: ExecutionExitCode) -> bool {
        let ended = |job: &Job| job.id == id && matches!(job.state, JobState::Done);
        let Some(index) = self.jobs.iter().position(ended) else {
            return false;
        };
        let job = self.jobs.remove(index);
        if job.is_current()
            && let Some(previous) = self.prev_job_mut()
        {
            previous.annotation = JobAnnotation::Current;
        }
        self.waited.extend(job.pid().map(|pid| (pid, exit_code)));
        self.waited_coprocesses.extend(job.coprocess);
        true
    }

    /// Returns the status of the ended job with the given process ID that `wait` returned.
    pub fn waited_status(&self, pid: sys::process::ProcessId) -> Option<ExecutionExitCode> {
        let waited = self
            .waited
            .iter()
            .rev()
            .find(|(waited_pid, _)| *waited_pid == pid);
        waited.map(|(_, exit_code)| *exit_code)
    }

    /// Returns the current job, if there is one.
    pub fn current_job(&self) -> Option<&Job> {
        self.jobs
            .iter()
            .find(|j| matches!(j.annotation, JobAnnotation::Current))
    }

    /// Returns a mutable reference to the current job, if there is one.
    pub fn current_job_mut(&mut self) -> Option<&mut Job> {
        self.jobs
            .iter_mut()
            .find(|j| matches!(j.annotation, JobAnnotation::Current))
    }

    /// Returns the previous job, if there is one.
    pub fn prev_job(&self) -> Option<&Job> {
        self.jobs
            .iter()
            .find(|j| matches!(j.annotation, JobAnnotation::Previous))
    }

    /// Returns a mutable reference to the previous job, if there is one.
    pub fn prev_job_mut(&mut self) -> Option<&mut Job> {
        self.jobs
            .iter_mut()
            .find(|j| matches!(j.annotation, JobAnnotation::Previous))
    }

    /// Removes the job with the given ID, as `disown` does. When it was the current job, the
    /// previous job becomes the current one.
    pub fn remove_job(&mut self, id: usize) {
        let job = self.jobs.iter().find(|job| job.id == id);
        let saved = job.and_then(|job| Some((job.pid()?, job.final_status?)));
        self.waited.extend(saved);
        let was_current = self.jobs.iter().any(|job| job.id == id && job.is_current());
        self.jobs.retain(|job| job.id != id);
        if was_current && let Some(job) = self.prev_job_mut() {
            job.annotation = JobAnnotation::Current;
        }
    }

    /// Tries to resolve the given job specification to a job.
    ///
    /// # Arguments
    ///
    /// * `job_spec` - The job specification to resolve.
    pub fn resolve_job_spec(&mut self, job_spec: &str) -> Option<&mut Job> {
        let remainder = job_spec.strip_prefix('%')?;

        match remainder {
            "%" | "+" => self.current_job_mut(),
            "-" => self.prev_job_mut(),
            s if s.chars().all(char::is_numeric) => {
                let id = s.parse::<usize>().ok()?;
                self.jobs.iter_mut().find(|j| j.id == id)
            }
            _ => {
                tracing::warn!(target: trace_categories::UNIMPLEMENTED, "unimplemented: job spec naming command: '{job_spec}'");
                None
            }
        }
    }

    /// Waits for all managed jobs to complete.
    pub async fn wait_all(&mut self) -> Result<Vec<Job>, error::Error> {
        self.wait_for_all().await?;
        Ok(self.take_completed_jobs())
    }

    /// Waits for managed jobs, retaining their results so an interrupted
    /// wait can still retry before accepting them.
    #[doc(hidden)]
    pub async fn wait_for_all(&mut self) -> Result<(), error::Error> {
        for job in &mut self.jobs {
            let _ = job.wait().await?;
        }
        self.waited.clear();
        Ok(())
    }

    /// Waits for the first of the given running jobs to end, and returns its result; the job is
    /// then no longer managed. A job that stops stays managed, and the wait goes on for the
    /// others. Returns `None` if no running job has one of the given IDs, or if each one stops.
    ///
    /// # Arguments
    ///
    /// * `job_ids` - The IDs of the jobs to wait for.
    pub async fn wait_for_first(
        &mut self,
        job_ids: &[usize],
    ) -> Result<Option<ExecutionResult>, error::Error> {
        loop {
            let waits: Vec<_> = self
                .jobs
                .iter_mut()
                .filter(|job| job_ids.contains(&job.id) && matches!(job.state, JobState::Running))
                .map(|job| Box::pin(async move { (job.id, job.wait().await) }))
                .collect();
            if waits.is_empty() {
                return Ok(None);
            }

            let ((job_id, result), _, _) = futures::future::select_all(waits).await;
            let result = result?;
            if self.remove_ended(job_id, result.exit_code) {
                return Ok(Some(result));
            }
        }
    }

    /// Polls all managed jobs for completion.
    pub fn poll(&mut self) -> Result<Vec<JobResult>, error::Error> {
        let mut results = Vec::with_capacity(self.jobs.len());

        let mut i = 0;
        while i != self.jobs.len() {
            // Keep a job whose wait was interrupted until the caller can
            // collect it, even if normal command-boundary polling reaps it.
            if self.jobs[i].wait_interrupted {
                if self.jobs[i].final_status.is_none()
                    && let Some(Ok(result)) = self.jobs[i].poll_done()?
                {
                    self.jobs[i].final_status = Some(result.exit_code);
                }
                i += 1;
                continue;
            }
            if let Some(result) = self.jobs[i].poll_done()? {
                let job = self.jobs.remove(i);
                results.push((job, result));
            } else if matches!(self.jobs[i].state, JobState::Done) {
                // TODO(jobs): This is a workaround to remove jobs that are done but for which we
                // don't know what happened.
                let job = self.jobs.remove(i);
                let status = job
                    .final_status
                    .map_or_else(ExecutionResult::success, Into::into);
                results.push((job, Ok(status)));
            } else {
                i += 1;
            }
        }

        Ok(results)
    }

    /// Removes completed jobs after an explicit wait accepts their results.
    #[doc(hidden)]
    pub fn take_completed_jobs(&mut self) -> Vec<Job> {
        let mut completed_jobs = vec![];

        let mut i = 0;
        while i != self.jobs.len() {
            if self.jobs[i].tasks.is_empty() {
                let job = self.jobs.remove(i);
                self.waited_coprocesses.extend(job.coprocess.clone());
                completed_jobs.push(job);
            } else {
                i += 1;
            }
        }

        completed_jobs
    }
}

/// Represents the current execution state of a job.
#[derive(Clone)]
pub enum JobState {
    /// Unknown state.
    Unknown,
    /// The job is running.
    Running,
    /// The job is stopped.
    Stopped,
    /// The job has completed.
    Done,
}

impl Display for JobState {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Unknown => write!(f, "Unknown"),
            Self::Running => write!(f, "Running"),
            Self::Stopped => write!(f, "Stopped"),
            Self::Done => write!(f, "Done"),
        }
    }
}

/// Represents an annotation for a job.
#[derive(Clone)]
pub enum JobAnnotation {
    /// No annotation.
    None,
    /// The job is the current job.
    Current,
    /// The job is the previous job.
    Previous,
}

impl Display for JobAnnotation {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::None => write!(f, ""),
            Self::Current => write!(f, "+"),
            Self::Previous => write!(f, "-"),
        }
    }
}

/// Encapsulates a set of processes managed by the shell as a single unit.
pub struct Job {
    /// The tasks that make up the job.
    tasks: VecDeque<JobTask>,

    /// The annotation of the job (e.g., current, previous).
    annotation: JobAnnotation,

    /// The shell-internal ID of the job.
    pub id: usize,

    /// The command line of the job.
    pub command_line: String,

    /// The current operational state of the job.
    pub state: JobState,
    // The builtin can observe completion just as a signal interrupts its wait.
    final_status: Option<crate::ExecutionExitCode>,
    wait_interrupted: bool,

    /// The ID of the shell's own that `$!` gives for the job when it has no process.
    own_pid: Option<sys::process::ProcessId>,

    /// Stops the shell code of a job in the background, which has no process to signal.
    abort: Option<futures::future::AbortHandle>,

    /// The running programs of a job in the background that runs only programs, which `kill`
    /// signals.
    processes: Option<JobProcesses>,

    /// The status of the job once `kill` ended its shell code.
    killed: Option<u8>,

    /// Whether the job started under job control, where SIGINT and SIGQUIT end its programs.
    under_job_control: bool,

    /// Whether the job is a copy for listing, in a shell that is not its parent.
    listing_copy: bool,

    /// The name and file descriptors of the coprocess that the job runs.
    pub(crate) coprocess: Option<(String, [crate::ShellFd; 2])>,
}

impl Display for Job {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "[{}]{:3}{}\t{}",
            self.id, self.annotation, self.state, self.command_line
        )
    }
}

impl Job {
    /// Returns a new job object.
    ///
    /// # Arguments
    ///
    /// * `children` - The job's known child processes.
    /// * `command_line` - The command line of the job.
    /// * `state` - The current operational state of the job.
    pub fn new<I>(tasks: I, command_line: String, state: JobState) -> Self
    where
        I: IntoIterator<Item = JobTask>,
    {
        Self {
            id: 0,
            tasks: tasks.into_iter().collect(),
            annotation: JobAnnotation::None,
            command_line,
            state,
            final_status: None,
            wait_interrupted: false,
            own_pid: None,
            abort: None,
            processes: None,
            killed: None,
            under_job_control: false,
            listing_copy: false,
            coprocess: None,
        }
    }

    /// Lets `kill` end the job, whose shell code runs in a task that it can stop.
    pub(crate) fn with_abort(
        mut self,
        abort: futures::future::AbortHandle,
        processes: Option<JobProcesses>,
        options: &crate::options::RuntimeOptions,
    ) -> Self {
        self.abort = Some(abort);
        self.processes = processes;
        self.under_job_control = options.enable_job_control;
        self
    }

    /// Returns a pid-style string for the job.
    pub fn to_pid_style_string(&self) -> String {
        let display_pid = self
            .representative_pid()
            .map_or(Cow::Borrowed("<pid unknown>"), |pid| {
                Cow::Owned(pid.to_string())
            });
        std::format!("[{}]{}\t{}", self.id, self.annotation, display_pid)
    }

    /// Returns the annotation of the job.
    pub fn annotation(&self) -> JobAnnotation {
        self.annotation.clone()
    }

    /// Returns the command name of the job.
    pub fn command_name(&self) -> &str {
        self.command_line
            .split_ascii_whitespace()
            .next()
            .unwrap_or_default()
    }

    /// Returns whether the job is the current job.
    pub const fn is_current(&self) -> bool {
        matches!(self.annotation, JobAnnotation::Current)
    }

    /// Returns whether the job is the previous job.
    pub const fn is_prev(&self) -> bool {
        matches!(self.annotation, JobAnnotation::Previous)
    }

    /// Polls whether the job has completed.
    pub fn poll_done(
        &mut self,
    ) -> Result<Option<Result<ExecutionResult, error::Error>>, error::Error> {
        let mut result: Option<Result<ExecutionResult, error::Error>> = None;

        tracing::debug!(target: trace_categories::JOBS, "Polling job {} for completion...", self.id);
        if self.tasks.is_empty() {
            return Ok(None);
        }

        if (self.processes.as_ref()).is_some_and(|programs| programs.stop_status().is_some()) {
            self.state = JobState::Stopped;
        }
        while !self.tasks.is_empty() {
            let task = &mut self.tasks[0];
            match task.poll() {
                Some(r) => {
                    self.tasks.remove(0);
                    result = Some(r);
                }
                None => {
                    return Ok(None);
                }
            }
        }

        tracing::debug!(target: trace_categories::JOBS, "Job {} has completed.", self.id);

        self.state = JobState::Done;

        let killed = self.killed;
        Ok(result.map(|result| result.map(|result| killed.map_or(result, ExecutionResult::new))))
    }

    /// Marks a job whose explicit wait must be able to observe its result again.
    #[doc(hidden)]
    pub const fn set_wait_interrupted(&mut self, interrupted: bool) {
        self.wait_interrupted = interrupted;
    }

    /// Waits for the job to complete.
    pub async fn wait(&mut self) -> Result<ExecutionResult, error::Error> {
        if let Some(status) = self.final_status {
            return Ok(status.into());
        }
        let mut result = ExecutionResult::success();

        while let Some(task) = self.tasks.back_mut() {
            let waited = match &self.processes {
                Some(programs) => tokio::select! {
                    waited = task.wait() => waited?,
                    status = programs.next_stop() => JobTaskWaitResult::Stopped(status),
                },
                None => task.wait().await?,
            };
            match waited {
                JobTaskWaitResult::Completed(execution_result) => {
                    result = execution_result;
                    self.tasks.pop_back();
                }
                JobTaskWaitResult::Stopped(result) => {
                    self.state = JobState::Stopped;
                    return Ok(result);
                }
            }
        }

        self.state = JobState::Done;
        let result = self.killed.map_or(result, ExecutionResult::new);
        self.final_status = Some(result.exit_code);
        Ok(result)
    }

    /// Moves the job to execute in the background.
    pub fn move_to_background(&mut self) -> Result<(), error::Error> {
        self.continue_job()
    }

    /// Moves the job to execute in the foreground.
    pub fn move_to_foreground(&mut self) -> Result<(), error::Error> {
        // The job gets the terminal before it's continued, so that it doesn't find itself in the
        // background and stop again on reading from the terminal. (Without a terminal, as in a
        // script that enables job control, there's none to give it, and it's continued anyway.)
        if let Some(pgid) = self.own_process_group()
            && let Err(err) = sys::terminal::move_to_foreground(pgid)
        {
            tracing::debug!(target: trace_categories::JOBS, "not giving job {} the terminal: {err}", self.id);
        }

        self.continue_job()
    }

    /// Continues the job, and records it running.
    fn continue_job(&mut self) -> Result<(), error::Error> {
        if matches!(self.state, JobState::Stopped) {
            self.continue_processes()?;
            self.state = JobState::Running;
        } else {
            // As bash does for `fg`, continue it anyway: it may have been stopped without the
            // shell noticing yet (e.g., by reading from the terminal in the background).
            let _ = self.continue_processes();
        }

        Ok(())
    }

    /// Continues the job's stopped processes: all of its process group, if it has one.
    fn continue_processes(&self) -> Result<(), error::Error> {
        if let Some(pgid) = self.own_process_group() {
            sys::signal::continue_process_group(pgid)
        } else if let Some(pid) = self.representative_pid() {
            sys::signal::continue_process(pid)
        } else if let Some(programs) = &self.processes {
            programs.continue_all();
            Ok(())
        } else {
            Err(error::ErrorKind::FailedToSendSignal.into())
        }
    }

    /// Checks whether the job can be signaled.
    pub fn check_signalable(&self) -> Result<(), error::Error> {
        if let Some(pgid) = self.own_process_group() {
            sys::signal::check_process_group_signalable(pgid)
        } else if let Some(pid) = self.representative_pid() {
            sys::signal::check_signalable(pid)
        } else if self.own_pid.is_some()
            && self.final_status.is_none()
            && !matches!(self.state, JobState::Done)
        {
            Ok(())
        } else {
            Err(error::ErrorKind::FailedToSendSignal.into())
        }
    }

    /// Kills the job: sends the signal to all of its process group, if it has one. A job sent
    /// SIGTERM or SIGHUP is also continued, so that it acts on it if it's stopped.
    ///
    /// # Arguments
    ///
    /// * `signal` - The signal to send to the job.
    pub fn kill(&mut self, signal: traps::TrapSignal) -> Result<(), error::Error> {
        if let Some(pgid) = self.own_process_group() {
            sys::signal::kill_process_group(pgid, signal)?;
        } else if let Some(pid) = self.representative_pid() {
            sys::signal::kill_process(pid, signal)?;
        } else {
            return self.kill_shell_code(signal);
        }

        // As bash does, continue a stopped job sent SIGTERM or SIGHUP, so that it acts on it;
        // and one not known to be stopped, which may have stopped without the shell's noticing.
        if sys::signal::continue_stopped_on(signal) {
            self.continue_job()?;
        }

        Ok(())
    }

    /// Sends a signal to a job of shell code, which has no process of its own. The job passes
    /// the signal to each program that it runs at the time. A signal that would end a process in
    /// the background ends a job that runs no program at the time; another signal does nothing
    /// to such a job.
    fn kill_shell_code(&mut self, signal: traps::TrapSignal) -> Result<(), error::Error> {
        self.note_final_status()?;
        let Some(abort) = self.abort.as_ref().filter(|_| self.final_status.is_none()) else {
            return Err(error::ErrorKind::FailedToSendSignal.into());
        };
        let ends = if self.under_job_control {
            sys::signal::ends_subshell(signal)
        } else {
            sys::signal::ends_background_job(signal)
        };
        let programs = self.processes.as_ref().map_or_else(Vec::new, |processes| {
            let running = (processes.running.lock()).unwrap_or_else(PoisonError::into_inner);
            if ends && running.is_empty() {
                let _ = processes.ended_by.set(signal);
            }
            running.clone()
        });
        for pid in &programs {
            let _ = sys::signal::kill_process(*pid, signal);
        }
        if ends && programs.is_empty() {
            abort.abort();
            let number = i32::try_from(signal).unwrap_or_default();
            self.killed = u8::try_from(128 + number).ok();
        }
        Ok(())
    }

    /// Keeps the status of the job if its shell code ended since the last poll, for a later
    /// `wait` on its process ID.
    pub fn note_final_status(&mut self) -> Result<(), error::Error> {
        if self.final_status.is_none()
            && let Some(result) = self.poll_done()?
        {
            self.final_status = Some(result?.exit_code);
        }
        Ok(())
    }

    /// Returns the status of the job once its shell code ended, if a poll or `kill` saw it end.
    pub const fn final_status(&self) -> Option<ExecutionExitCode> {
        self.final_status
    }

    /// Returns whether the job is a copy for listing, which this shell can't wait for.
    pub const fn is_listing_copy(&self) -> bool {
        self.listing_copy
    }

    /// Returns the process ID of the job for `$!`, `wait`, and `kill`: that of its first process,
    /// or else its ID of the shell's own.
    pub fn pid(&self) -> Option<sys::process::ProcessId> {
        self.representative_pid().or(self.own_pid)
    }

    /// Tries to retrieve a "representative" pid for the job.
    pub fn representative_pid(&self) -> Option<sys::process::ProcessId> {
        for task in &self.tasks {
            match task {
                JobTask::External(p) => {
                    if let Some(pid) = p.pid() {
                        return Some(pid);
                    }
                }
                JobTask::Internal(_) => (),
            }
        }
        None
    }

    /// Tries to retrieve the process group ID (PGID) of the job: that of its own process group,
    /// if it has one, or else its representative pid.
    pub fn process_group_id(&self) -> Option<sys::process::ProcessId> {
        self.own_process_group()
            .or_else(|| self.representative_pid())
    }

    /// Returns the job's own process group, if it has one: under job control, its processes
    /// run in a group of their own, which needn't be led by the first of them.
    fn own_process_group(&self) -> Option<sys::process::ProcessId> {
        self.tasks.iter().find_map(|task| match task {
            JobTask::External(child) => child.pgid(),
            JobTask::Internal(_) => None,
        })
    }
}
