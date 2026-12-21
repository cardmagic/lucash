use std::io::Write;

use brush_core::{ExecutionExitCode, ExecutionResult, builtins, error, jobs::JobManager};

/// Wait for jobs to terminate.
#[derive(winnow_args::Args)]
#[arg(disable_help_short, disable_version_flag, disable_help_subcommand)]
pub(crate) struct WaitCommand {
    /// Wait for specified job to terminate (instead of change status).
    #[arg(short = 'f')]
    wait_for_terminate: bool,

    /// Wait for a single job to change status; if jobs are specified, waits for
    /// the first to change status, and otherwise waits for the next change.
    #[arg(short = 'n')]
    wait_for_first_or_next: bool,

    /// Name of variable to receive the job ID of the job whose status is indicated.
    #[arg(short = 'p', value_name = "VAR_NAME")]
    variable_to_receive_id: Option<String>,

    /// Process IDs or job specs to wait for.
    #[arg(positional)]
    ids: Vec<String>,
}

brush_winnow_args_adapter::impl_parse_args!(WaitCommand);

/// What an operand of `wait` names.
enum Operand {
    /// The job with this ID.
    Job(usize),
    /// A job spec that names no job.
    NoSuchJob,
    /// The process ID of an ended job that `wait` returned, with its status.
    Ended(ExecutionExitCode),
    /// A process ID that is no job's.
    NotAChild,
    /// Neither a process ID nor a job spec.
    Invalid,
}

impl Operand {
    /// Resolves an operand to the job that it names, if any.
    fn resolve(jobs: &mut JobManager, operand: &str) -> Self {
        if operand.starts_with('%') {
            let job = jobs
                .resolve_job_spec(operand)
                .filter(|job| !job.is_listing_copy());
            return job.map_or(Self::NoSuchJob, |job| Self::Job(job.id));
        }
        if operand.is_empty() || !operand.bytes().all(|byte| byte.is_ascii_digit()) {
            return Self::Invalid;
        }
        let Ok(pid) = operand.parse() else {
            return Self::NotAChild;
        };
        if let Some(job) =
            (jobs.jobs.iter()).find(|job| job.pid() == Some(pid) && !job.is_listing_copy())
        {
            return Self::Job(job.id);
        }
        jobs.waited_status(pid).map_or(Self::NotAChild, Self::Ended)
    }
}

impl<SE: brush_core::ShellExtensions> builtins::Builtin<SE> for WaitCommand {
    type Error = brush_core::Error;

    async fn execute(
        self,
        mut context: brush_core::ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, Self::Error> {
        if self.wait_for_terminate {
            return error::unimp("wait -f");
        }
        if self.variable_to_receive_id.is_some() {
            return error::unimp("wait -p");
        }

        if context.shell.is_subshell() {
            let result = self.wait_for_jobs(&mut context).await?;
            return Ok(self.finish_wait(&mut context, result));
        }
        let Some(pending) = context.shell.watch_wait_signals()? else {
            let result = self.wait_for_jobs(&mut context).await?;
            return Ok(self.finish_wait(&mut context, result));
        };
        let signal = async {
            loop {
                if let Some(signal) = pending() {
                    break signal;
                }
                tokio::time::sleep(std::time::Duration::from_millis(10)).await;
            }
        };
        let interrupted = tokio::select! {
            biased;
            signal = signal => signal,
            result = self.wait_for_jobs(&mut context) => match pending() {
                Some(signal) => signal,
                None => return Ok(self.finish_wait(&mut context, result?)),
            },
        };

        self.set_wait_interrupted(context.shell.jobs_mut(), true);
        // Release the job-table borrow before running the trap. A later wait
        // can still collect the background job's result.
        context
            .shell
            .finish_interrupted_wait(interrupted, &context.params)
            .await
    }
}

impl WaitCommand {
    async fn wait_for_jobs<SE: brush_core::ShellExtensions>(
        &self,
        context: &mut brush_core::ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, error::Error> {
        if self.wait_for_first_or_next {
            return self.wait_for_first(context).await;
        }
        if self.ids.is_empty() {
            context.shell.jobs_mut().wait_for_all().await?;
            return Ok(ExecutionResult::success());
        }

        let mut result = ExecutionResult::success();
        for id in &self.ids {
            let (message, exit_code) = match Operand::resolve(context.shell.jobs_mut(), id) {
                Operand::Job(job_id) => {
                    let jobs = &mut context.shell.jobs_mut().jobs;
                    let Some(job) = jobs.iter_mut().find(|job| job.id == job_id) else {
                        continue;
                    };
                    // Take the job's status, but not its control flow: an `exit` in a
                    // background job ends only that job.
                    let exit_code = job.wait().await?.exit_code;
                    context.shell.jobs_mut().remove_ended(job_id, exit_code);
                    result = exit_code.into();
                    continue;
                }
                Operand::Ended(exit_code) => {
                    result = exit_code.into();
                    continue;
                }
                Operand::NoSuchJob => (format!("{id}: no such job"), ExecutionExitCode::NotFound),
                Operand::NotAChild => (
                    format!("pid {id} is not a child of this shell"),
                    ExecutionExitCode::NotFound,
                ),
                Operand::Invalid => (
                    format!("`{id}': not a pid or valid job spec"),
                    ExecutionExitCode::GeneralError,
                ),
            };
            writeln!(context.stderr(), "{}: {message}", context.command_name)?;
            result = exit_code.into();
        }
        Ok(result)
    }

    fn set_wait_interrupted(&self, jobs: &mut brush_core::jobs::JobManager, interrupted: bool) {
        if self.ids.is_empty() {
            for job in &mut jobs.jobs {
                job.set_wait_interrupted(interrupted);
            }
        } else {
            for id in &self.ids {
                if let Some(job) = jobs.resolve_job_spec(id) {
                    job.set_wait_interrupted(interrupted);
                }
            }
        }
    }

    fn finish_wait(
        &self,
        context: &mut brush_core::ExecutionContext<'_, impl brush_core::ShellExtensions>,
        result: ExecutionResult,
    ) -> ExecutionResult {
        self.set_wait_interrupted(context.shell.jobs_mut(), false);
        if self.ids.is_empty() {
            context.shell.jobs_mut().take_completed_jobs();
        }
        context.shell.forget_waited_coprocesses();
        result
    }
}

impl WaitCommand {
    /// Waits for the first of the jobs that the operands name, or of all jobs, to end. Returns
    /// status 127 when there is no such job.
    async fn wait_for_first<SE: brush_core::ShellExtensions>(
        &self,
        context: &mut brush_core::ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, brush_core::Error> {
        let mut job_ids = vec![];
        for id in &self.ids {
            let message = match Operand::resolve(context.shell.jobs_mut(), id) {
                Operand::Job(job_id) => {
                    job_ids.push(job_id);
                    continue;
                }
                Operand::NoSuchJob => format!("{id}: no such job"),
                Operand::Ended(_) | Operand::NotAChild | Operand::Invalid => {
                    format!("`{id}': not a pid or valid job spec")
                }
            };
            writeln!(context.stderr(), "{}: {message}", context.command_name)?;
        }
        if self.ids.is_empty() {
            job_ids = context.shell.jobs().jobs.iter().map(|job| job.id).collect();
        }

        let result = context.shell.jobs_mut().wait_for_first(&job_ids).await?;
        Ok(result.map_or_else(
            || ExecutionExitCode::NotFound.into(),
            |result| result.exit_code.into(),
        ))
    }
}
