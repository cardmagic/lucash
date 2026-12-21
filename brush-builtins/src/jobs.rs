use std::io::Write;

use brush_core::{ExecutionResult, builtins, error, jobs};

/// Manage jobs.
#[derive(winnow_args::Args)]
#[arg(disable_help_short, disable_version_flag, disable_help_subcommand)]
pub(crate) struct JobsCommand {
    /// Also show process IDs.
    #[arg(short = 'l')]
    also_show_pids: bool,

    /// List only jobs that have changed status since the last notification.
    #[arg(short = 'n')]
    list_changed_only: bool,

    /// Show only process IDs.
    #[arg(short = 'p')]
    show_pids_only: bool,

    /// Show only running jobs.
    #[arg(short = 'r')]
    running_jobs_only: bool,

    /// Show only stopped jobs.
    #[arg(short = 's')]
    stopped_jobs_only: bool,

    /// Job specs to list.
    // TODO(jobs): Add -x option
    #[arg(positional)]
    job_specs: Vec<String>,
}

brush_winnow_args_adapter::impl_parse_args!(JobsCommand);

impl<SE: brush_core::ShellExtensions> builtins::Builtin<SE> for JobsCommand {
    type Error = brush_core::Error;

    async fn execute(
        self,
        context: brush_core::ExecutionContext<'_, SE>,
    ) -> Result<brush_core::ExecutionResult, Self::Error> {
        if self.also_show_pids {
            return error::unimp("jobs -l");
        }
        if self.list_changed_only {
            return error::unimp("jobs -n");
        }

        if self.job_specs.is_empty() {
            let mut ended = vec![];
            for job in &mut context.shell.jobs_mut().jobs {
                if job.note_final_status().is_ok()
                    && let Some(status) = job.final_status()
                {
                    ended.push((job.id, status));
                }
            }
            for job in &context.shell.jobs().jobs {
                self.display_job(&context, job)?;
            }
            // A finished job that -r or -s leaves out stays for a later report.
            if self.running_jobs_only || self.stopped_jobs_only {
                return Ok(ExecutionResult::success());
            }
            for (id, exit_code) in ended {
                context.shell.jobs_mut().remove_ended(id, exit_code);
            }
            let done = |job: &&jobs::Job| matches!(job.state, jobs::JobState::Done);
            let done: Vec<usize> = context
                .shell
                .jobs()
                .jobs
                .iter()
                .filter(done)
                .map(|job| job.id)
                .collect();
            for id in done {
                context.shell.jobs_mut().remove_job(id);
            }
            return Ok(ExecutionResult::success());
        }

        let mut result = ExecutionResult::success();
        for spec in &self.job_specs {
            let (id, ended) = match context.shell.jobs_mut().resolve_job_spec(spec) {
                Some(job) => {
                    let ended = job.poll_done()?.and_then(Result::ok);
                    (Some(job.id), ended.map(|result| result.exit_code))
                }
                None => (None, None),
            };
            let Some(job) = context
                .shell
                .jobs()
                .jobs
                .iter()
                .find(|job| Some(job.id) == id)
            else {
                writeln!(
                    context.stderr(),
                    "{}: {spec}: no such job",
                    context.command_name
                )?;
                result = ExecutionResult::general_error();
                continue;
            };
            self.display_job(&context, job)?;
            if let (Some(id), Some(exit_code)) = (id, ended) {
                context.shell.jobs_mut().remove_ended(id, exit_code);
            }
        }
        Ok(result)
    }
}

impl JobsCommand {
    fn display_job(
        &self,
        context: &brush_core::ExecutionContext<'_, impl brush_core::ShellExtensions>,
        job: &jobs::Job,
    ) -> Result<(), brush_core::Error> {
        if self.running_jobs_only && !matches!(job.state, jobs::JobState::Running) {
            return Ok(());
        }
        if self.stopped_jobs_only && !matches!(job.state, jobs::JobState::Stopped) {
            return Ok(());
        }

        if self.show_pids_only {
            if let Some(pid) = job.representative_pid() {
                writeln!(context.stdout(), "{pid}")?;
            }
        } else {
            writeln!(context.stdout(), "{job}")?;
        }

        Ok(())
    }
}
