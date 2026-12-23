use std::io::Write;

use brush_core::{ExecutionExitCode, ExecutionResult, builtins, jobs};

/// Moves a job to run in the background.
#[derive(winnow_args::Args)]
#[arg(
    disable_help_short,
    disable_version_flag,
    disable_help_subcommand,
    unknown_flags = "value"
)]
pub(crate) struct BgCommand {
    /// List of job specs to move to background.
    #[arg(positional)]
    job_specs: Vec<String>,
}

brush_winnow_args_adapter::impl_parse_args!(
    BgCommand,
    parse = |invocation| crate::loop_count::take_words::<Self>(invocation)
        .map(|job_specs| Self { job_specs })
);

impl<SE: brush_core::ShellExtensions> builtins::Builtin<SE> for BgCommand {
    type Error = brush_core::Error;

    async fn execute(
        self,
        context: brush_core::ExecutionContext<'_, SE>,
    ) -> Result<brush_core::ExecutionResult, Self::Error> {
        if let Some(failure) = check_usage(&context, &self.job_specs)? {
            return Ok(failure);
        }

        let mut exit_code = ExecutionResult::success();
        let job_specs = operands(&self.job_specs);

        if !job_specs.is_empty() {
            for job_spec in job_specs {
                if let Some(job) = context.shell.jobs_mut().resolve_job_spec(job_spec) {
                    let running = running_job_id(job);
                    job.move_to_background()?;
                    warn_if_running(&context, running)?;
                } else {
                    writeln!(
                        context.stderr(),
                        "{}: {}: no such job",
                        context.command_name,
                        job_spec
                    )?;
                    exit_code = ExecutionResult::general_error();
                }
            }
        } else {
            if let Some(job) = context.shell.jobs_mut().current_job_mut() {
                let running = running_job_id(job);
                job.move_to_background()?;
                warn_if_running(&context, running)?;
            } else {
                writeln!(context.stderr(), "{}: no current job", context.command_name)?;
                exit_code = ExecutionResult::general_error();
            }
        }

        Ok(exit_code)
    }
}

/// Returns the ID of the job if it isn't known to be stopped. (`bg` continues such a job
/// anyway, as it may have been stopped without the shell's noticing.)
fn running_job_id(job: &jobs::Job) -> Option<usize> {
    (!matches!(job.state, jobs::JobState::Stopped)).then_some(job.id)
}

/// Warns, as bash does, that a job not known to be stopped is already in the background.
fn warn_if_running<SE: brush_core::ShellExtensions>(
    context: &brush_core::ExecutionContext<'_, SE>,
    running_job_id: Option<usize>,
) -> Result<(), brush_core::Error> {
    if let Some(id) = running_job_id {
        writeln!(
            context.stderr(),
            "{}: job {id} already in background",
            context.command_name
        )?;
    }
    Ok(())
}

/// Returns the failure of `fg` or `bg`, as bash checks it before it reads the job specs: no job
/// control, or an option, which they take none of: a first word that starts with `-`, other
/// than `-` and `--`.
pub(crate) fn check_usage<SE: brush_core::ShellExtensions>(
    context: &brush_core::ExecutionContext<'_, SE>,
    job_specs: &[String],
) -> Result<Option<ExecutionResult>, brush_core::Error> {
    if !context.shell.options().enable_job_control {
        writeln!(context.stderr(), "{}: no job control", context.command_name)?;
        return Ok(Some(ExecutionResult::general_error()));
    }
    let Some(option) = job_specs
        .first()
        .filter(|word| word.len() > 1 && word.starts_with('-') && *word != "--")
    else {
        return Ok(None);
    };
    writeln!(
        context.stderr(),
        "{}: {option}: invalid option",
        context.command_name
    )?;
    Ok(Some(ExecutionExitCode::InvalidUsage.into()))
}

/// Returns the job specs among the words of `fg` or `bg`, after a first `--`.
pub(crate) fn operands(words: &[String]) -> &[String] {
    match words {
        [first, rest @ ..] if first == "--" => rest,
        words => words,
    }
}
