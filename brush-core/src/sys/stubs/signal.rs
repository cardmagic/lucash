//! Signal processing utilities

use crate::{error, sys, traps};

/// A stub enum representing system signals on unsupported platforms.
#[allow(unnameable_types)]
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub enum Signal {}

impl Signal {
    /// Returns an iterator over all possible signals.
    pub fn iterator() -> impl Iterator<Item = Self> {
        std::iter::empty()
    }

    /// Converts the signal into its corresponding name as a `&'static str`.
    pub const fn as_str(self) -> &'static str {
        ""
    }

    /// Creates a `Signal` from a string representation.
    pub fn from_str(s: &str) -> Result<Self, error::Error> {
        Err(error::ErrorKind::InvalidSignal(s.into()).into())
    }
}

impl TryFrom<i32> for Signal {
    type Error = error::Error;

    fn try_from(value: i32) -> Result<Self, Self::Error> {
        Err(error::ErrorKind::InvalidSignal(std::format!("{value}")).into())
    }
}

pub(crate) fn continue_process(_pid: sys::process::ProcessId) -> Result<(), error::Error> {
    Err(error::ErrorKind::NotSupportedOnThisPlatform("continuing process").into())
}

pub(crate) fn continue_process_group(_pgid: sys::process::ProcessId) -> Result<(), error::Error> {
    Err(error::ErrorKind::NotSupportedOnThisPlatform("continuing process group").into())
}

/// Checks whether a specific process exists and can be signaled.
///
/// This is a stub implementation that returns an error.
pub fn check_signalable(_pid: sys::process::ProcessId) -> Result<(), error::Error> {
    Err(error::ErrorKind::NotSupportedOnThisPlatform("checking process").into())
}

/// Sends a signal to a specific process.
///
/// This is a stub implementation that returns an error.
pub fn kill_process(
    _pid: sys::process::ProcessId,
    _signal: traps::TrapSignal,
) -> Result<(), error::Error> {
    Err(error::ErrorKind::NotSupportedOnThisPlatform("killing process").into())
}

pub(crate) fn check_process_group_signalable(
    _pgid: sys::process::ProcessId,
) -> Result<(), error::Error> {
    Err(error::ErrorKind::NotSupportedOnThisPlatform("checking process group").into())
}

pub(crate) fn kill_process_group(
    _pgid: sys::process::ProcessId,
    _signal: traps::TrapSignal,
) -> Result<(), error::Error> {
    Err(error::ErrorKind::NotSupportedOnThisPlatform("killing process group").into())
}

pub(crate) const fn continue_stopped_on(_signal: traps::TrapSignal) -> bool {
    false
}

pub(crate) const fn ends_background_job(_signal: traps::TrapSignal) -> bool {
    false
}

pub(crate) fn lead_new_process_group() -> Result<(), error::Error> {
    Ok(())
}

pub(crate) struct FakeSignal {}

impl FakeSignal {
    fn new() -> Self {
        Self {}
    }

    pub async fn recv(&self) {
        futures::future::pending::<()>().await;
    }
}

pub(crate) fn tstp_signal_listener() -> Result<FakeSignal, error::Error> {
    Ok(FakeSignal::new())
}

pub(crate) fn chld_signal_listener() -> Result<FakeSignal, error::Error> {
    Ok(FakeSignal::new())
}

/// Waits for Ctrl-C; on this platform, it never arrives.
pub async fn await_ctrl_c() -> std::io::Result<()> {
    FakeSignal::new().recv().await;
    Ok(())
}

pub(crate) use await_ctrl_c as await_child_interrupt;

pub(crate) const fn can_observe_wait_trap(_trap: traps::TrapSignal) -> bool {
    false
}

pub(crate) const fn ends_subshell(_trap: traps::TrapSignal) -> bool {
    false
}

pub(crate) const fn ends_shell(_trap: traps::TrapSignal) -> bool {
    false
}

/// Returns the first of the signals that the process caught, if any.
pub const fn caught_signal(_signals: &[traps::TrapSignal]) -> Option<traps::TrapSignal> {
    None
}

pub(crate) async fn caught_one_of(_signals: &[traps::TrapSignal]) -> traps::TrapSignal {
    std::future::pending().await
}

#[allow(clippy::unnecessary_wraps, reason = "shares the Unix interface")]
pub(crate) const fn end_process(_trap: traps::TrapSignal) -> Result<(), error::Error> {
    Ok(())
}

pub(crate) const fn is_ignored(_trap: traps::TrapSignal) -> bool {
    false
}

pub(crate) const fn can_catch(_trap: traps::TrapSignal) -> bool {
    false
}

#[allow(clippy::unnecessary_wraps, reason = "shares the Unix interface")]
pub(crate) const fn catch(_signal: Signal) -> std::io::Result<()> {
    Ok(())
}

#[allow(clippy::unnecessary_wraps, reason = "shares the Unix interface")]
pub(crate) const fn discard_in_shell(_signal: Signal) -> std::io::Result<()> {
    Ok(())
}

#[allow(clippy::unnecessary_wraps, reason = "shares the Unix interface")]
pub(crate) const fn ignore(_signal: Signal) -> std::io::Result<()> {
    Ok(())
}

#[allow(clippy::unnecessary_wraps, reason = "shares the Unix interface")]
pub(crate) const fn release(_signal: Signal) -> std::io::Result<()> {
    Ok(())
}

pub(crate) const fn take_caught(_signal: Signal) -> bool {
    false
}

pub(crate) const fn ended_program_description(_signal: i32) -> Option<String> {
    None
}

pub(crate) fn mask_sigttou() -> Result<(), error::Error> {
    Ok(())
}

pub(crate) fn poll_for_stopped_children(
    _pid: sys::process::ProcessId,
) -> Result<Option<i32>, error::Error> {
    Ok(None)
}

pub(crate) fn poll_for_stopped_child(
    _pid: sys::process::ProcessId,
) -> Result<Option<i32>, error::Error> {
    Ok(None)
}

pub(crate) struct ScopedSignal;

impl ScopedSignal {
    #[allow(clippy::unnecessary_wraps, reason = "shares the Unix interface")]
    pub(crate) const fn watch_with_disposition(
        _signal: traps::TrapSignal,
        _ignore: bool,
    ) -> std::io::Result<Option<Self>> {
        Ok(None)
    }

    #[allow(clippy::unused_self, reason = "shares the Unix interface")]
    pub(crate) const fn take(&self) -> Option<traps::TrapSignal> {
        None
    }
}
