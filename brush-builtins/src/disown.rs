use std::io::Write;

use brush_core::{ExecutionResult, builtins, jobs};

/// Remove jobs from the table of jobs.
#[derive(winnow_args::Args)]
#[arg(disable_help_short, disable_version_flag, disable_help_subcommand)]
pub(crate) struct DisownCommand {
    /// Keep each job in the table, marked to get no SIGHUP when the shell exits.
    #[arg(short = 'h')]
    keep_in_table: bool,

    /// Remove all jobs, when no job spec is given.
    #[arg(short = 'a')]
    all_jobs: bool,

    /// Remove only the running jobs, when no job spec is given.
    #[arg(short = 'r')]
    running_jobs_only: bool,

    /// Job specs of the jobs to remove.
    #[arg(positional)]
    job_specs: Vec<String>,
}

brush_winnow_args_adapter::impl_parse_args!(DisownCommand);

impl<SE: brush_core::ShellExtensions> builtins::Builtin<SE> for DisownCommand {
    type Error = brush_core::Error;

    async fn execute(
        self,
        context: brush_core::ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, Self::Error> {
        if self.job_specs.is_empty() && (self.all_jobs || self.running_jobs_only) {
            for job in &mut context.shell.jobs_mut().jobs {
                let _ = job.note_final_status();
            }
            let kept = |job: &jobs::Job| {
                self.keep_in_table
                    || (self.running_jobs_only && !matches!(job.state, jobs::JobState::Running))
            };
            context.shell.jobs_mut().jobs.retain(kept);
            return Ok(ExecutionResult::success());
        }

        let mut result = ExecutionResult::success();
        let specs = if self.job_specs.is_empty() {
            vec![String::from("%+")]
        } else {
            self.job_specs
        };
        let mut ids = Vec::with_capacity(specs.len());
        for spec in specs {
            let table = context.shell.jobs_mut();
            let Some(id) = table.resolve_job_spec(&spec).map(|job| job.id) else {
                let name = if spec == "%+" { "current" } else { &spec };
                writeln!(
                    context.stderr(),
                    "{}: {name}: no such job",
                    context.command_name
                )?;
                result = ExecutionResult::general_error();
                continue;
            };
            ids.push(id);
        }
        if !self.keep_in_table {
            for id in ids {
                context.shell.jobs_mut().remove_job(id);
            }
        }
        Ok(result)
    }
}
