//! The process IDs of subshells, which run in the shell's process, and the signals that
//! `kill` sends to them.

use std::sync::atomic::{AtomicI32, Ordering};
use std::sync::{Arc, Mutex, PoisonError, Weak};

use crate::{sys::process::ProcessId, traps::TrapSignal};

/// The first process ID that a subshell gets. It is above the highest process ID of each
/// system, and above the IDs that jobs get, so that no process has one.
const FIRST_SUBSHELL_PID: ProcessId = 1 << 23;

static NEXT_PID: AtomicI32 = AtomicI32::new(FIRST_SUBSHELL_PID);

/// The running subshells, by process ID.
static SUBSHELLS: Mutex<Vec<(ProcessId, Weak<Mailbox>)>> = Mutex::new(Vec::new());

/// The signals sent to a subshell that it hasn't acted on yet.
#[derive(Default)]
struct Mailbox(Mutex<Vec<TrapSignal>>);

/// The process ID of a subshell, and the signals sent to it.
pub(crate) struct SubshellProcess {
    pid: ProcessId,
    mailbox: Arc<Mailbox>,
}

impl SubshellProcess {
    /// Gives a new subshell a process ID of its own.
    pub(crate) fn new() -> Self {
        let pid = NEXT_PID.fetch_add(1, Ordering::Relaxed);
        let mailbox = Arc::new(Mailbox::default());
        let mut subshells = SUBSHELLS.lock().unwrap_or_else(PoisonError::into_inner);
        subshells.retain(|(_, mailbox)| mailbox.strong_count() > 0);
        subshells.push((pid, Arc::downgrade(&mailbox)));
        drop(subshells);
        Self { pid, mailbox }
    }

    /// Returns the process ID of the subshell: `$BASHPID`.
    pub(crate) const fn pid(&self) -> ProcessId {
        self.pid
    }

    /// Takes the first signal sent to the subshell that it hasn't acted on, if any.
    pub(crate) fn take_signal(&self) -> Option<TrapSignal> {
        let mut signals = self
            .mailbox
            .0
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        (!signals.is_empty()).then(|| signals.remove(0))
    }
}

/// Sends a signal to each running subshell that `pid` names.
///
/// For a process ID, that's the subshell with it. For 0, that's each subshell, as a signal
/// to the process group reaches each one. For `None`, sends nothing, as signal 0 does.
/// Returns whether `pid` names a running subshell.
///
/// # Arguments
///
/// * `pid` - The process ID, or 0.
/// * `signal` - The signal to send, if any.
pub fn send(pid: ProcessId, signal: Option<TrapSignal>) -> bool {
    let subshells = SUBSHELLS.lock().unwrap_or_else(PoisonError::into_inner);
    let mut found = false;
    for (subshell, mailbox) in subshells.iter() {
        let Some(mailbox) = mailbox.upgrade().filter(|_| pid == 0 || pid == *subshell) else {
            continue;
        };
        found = true;
        if let Some(signal) = signal {
            mailbox
                .0
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .push(signal);
        }
    }
    drop(subshells);
    found
}
