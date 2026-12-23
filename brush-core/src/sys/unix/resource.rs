//! Resource utilities

use crate::error;

/// Returns the user and system CPU time used by the current process;
/// expressed as a tuple containing user time and system time, in that order.
pub fn get_self_user_and_system_time()
-> Result<(std::time::Duration, std::time::Duration), error::Error> {
    let usage = nix::sys::resource::getrusage(nix::sys::resource::UsageWho::RUSAGE_SELF)?;
    Ok((
        convert_rusage_time(usage.user_time()),
        convert_rusage_time(usage.system_time()),
    ))
}

/// Returns the user and system CPU time used by child processes; expressed
/// as a tuple containing user time and system time, in that order.
pub fn get_children_user_and_system_time()
-> Result<(std::time::Duration, std::time::Duration), error::Error> {
    let usage = nix::sys::resource::getrusage(nix::sys::resource::UsageWho::RUSAGE_CHILDREN)?;
    Ok((
        convert_rusage_time(usage.user_time()),
        convert_rusage_time(usage.system_time()),
    ))
}

const fn convert_rusage_time(time: nix::sys::time::TimeVal) -> std::time::Duration {
    #[allow(clippy::cast_sign_loss)]
    #[allow(clippy::cast_possible_truncation)]
    std::time::Duration::new(time.tv_sec() as u64, time.tv_usec() as u32 * 1000)
}

/// The soft limit of open files that the user set, while the shell runs with a higher one.
static USER_OPEN_FILES: std::sync::Mutex<Option<u64>> = std::sync::Mutex::new(None);

/// Runs `op`, and when it fails because the process has as many open files as its soft limit
/// allows, raises that limit toward the hard limit and runs `op` again. The shell runs its
/// subshells, substitutions, and pipeline stages in its own process, so it holds the files of
/// what bash runs in many processes.
pub(crate) fn with_more_open_files<T>(
    mut op: impl FnMut() -> std::io::Result<T>,
) -> std::io::Result<T> {
    loop {
        match op() {
            Err(err) if err.raw_os_error() == Some(nix::libc::EMFILE) && raise_open_files() => {}
            result => return result,
        }
    }
}

/// Doubles the soft limit of open files, up to the hard limit. Returns whether it rose.
fn raise_open_files() -> bool {
    use nix::sys::resource::{Resource, getrlimit, setrlimit};
    let Ok((soft, hard)) = getrlimit(Resource::RLIMIT_NOFILE) else {
        return false;
    };
    let raised = soft.saturating_mul(2).min(hard);
    if raised <= soft || setrlimit(Resource::RLIMIT_NOFILE, raised, hard).is_err() {
        return false;
    }
    let mut user = USER_OPEN_FILES
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    user.get_or_insert(soft);
    true
}

/// Returns the soft limit of open files that the user set, if the shell raised its own.
pub(crate) fn user_open_files() -> Option<u64> {
    *USER_OPEN_FILES
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
}

/// Returns the soft and hard limits of open files as the user set them.
pub fn open_files_limit() -> std::io::Result<(u64, u64)> {
    let (soft, hard) = nix::sys::resource::getrlimit(nix::sys::resource::Resource::RLIMIT_NOFILE)?;
    Ok((user_open_files().unwrap_or(soft), hard))
}

/// Sets the limits of open files that the user asks for, which ends a raise of the shell's own.
pub fn set_open_files_limit(soft: u64, hard: u64) -> std::io::Result<()> {
    nix::sys::resource::setrlimit(nix::sys::resource::Resource::RLIMIT_NOFILE, soft, hard)?;
    *USER_OPEN_FILES
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner) = None;
    Ok(())
}
