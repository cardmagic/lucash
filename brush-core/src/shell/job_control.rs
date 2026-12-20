//! Job management for shell instances.

use std::io::Write;

use crate::{error, extensions};

impl<SE: extensions::ShellExtensions> crate::Shell<SE> {
    /// Checks for completed jobs in the shell, reporting any changes found. A shell that is not
    /// interactive keeps its finished jobs until `wait` or `jobs` reports them, as bash does.
    pub fn check_for_completed_jobs(&mut self) -> Result<(), error::Error> {
        if !self.options.interactive {
            return Ok(());
        }
        let results = self.jobs.poll()?;

        if self.options.enable_job_control {
            for (job, _result) in results {
                writeln!(self.stderr(), "{job}")?;
            }
        }

        Ok(())
    }
}
