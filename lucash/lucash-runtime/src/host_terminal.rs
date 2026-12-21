//! The terminal of the vt line editor on WASI.
//!
//! The host sends each key as the user presses it and shows nothing itself,
//! such as the xterm.js terminal of the browser playground. WASI has no raw
//! mode to switch to, so the terminal tells the host about each switch with an
//! operating system command (OSC 6973). In line mode the host edits and echoes
//! a line, and sends it with a newline at its end, the same as a terminal in
//! cooked mode.

use std::io::Write;
use std::sync::atomic::{AtomicBool, Ordering};

use brush_interactive::vt::Terminal;

/// The signal that the shell edits the line, so the host sends each key.
pub const RAW_MODE: &str = "\x1b]6973;raw\x07";

/// The signal that a command reads lines, so the host edits each line.
pub const LINE_MODE: &str = "\x1b]6973;line\x07";

/// The widest terminal that `COLUMNS` can give. A larger value is not a real
/// terminal, and the line editor fills a row with spaces.
const MAX_COLUMNS: usize = 4096;

static ENABLED: AtomicBool = AtomicBool::new(false);

/// Lets [`host_terminal`] give a terminal. Only a build for WASI needs one,
/// because brush has no vt terminal of its own there.
pub(crate) fn enable() {
    ENABLED.store(cfg!(target_os = "wasi"), Ordering::Relaxed);
}

/// Returns the terminal for the vt line editor on WASI.
///
/// The width comes from `COLUMNS`, and the signals go to standard error, where
/// the line editor draws. It gives none on a target where brush has a vt
/// terminal of its own, and none before the lucash hooks are set, so that the
/// brush binary does not change.
pub fn host_terminal() -> Option<RawHostTerminal> {
    if !ENABLED.load(Ordering::Relaxed) {
        return None;
    }
    let columns = std::env::var("COLUMNS").ok();
    Some(RawHostTerminal::new(
        columns.as_deref(),
        Box::new(std::io::stderr()),
    ))
}

/// A terminal that sends its mode switches to the host.
pub struct RawHostTerminal {
    columns: Option<usize>,
    signals: Box<dyn Write + Send>,
}

impl RawHostTerminal {
    /// Returns a terminal with the width that the text gives, in columns, and
    /// that writes its signals to `signals`. A text that is not a positive
    /// number, or a number over 4096, gives no width.
    pub fn new(columns: Option<&str>, signals: Box<dyn Write + Send>) -> Self {
        let columns = columns
            .and_then(|value| value.trim().parse::<usize>().ok())
            .filter(|&columns| columns > 0 && columns <= MAX_COLUMNS);
        Self { columns, signals }
    }

    fn signal(&mut self, signal: &str) -> std::io::Result<()> {
        self.signals.write_all(signal.as_bytes())?;
        self.signals.flush()
    }
}

impl Terminal for RawHostTerminal {
    fn enable_raw_mode(&mut self) -> std::io::Result<()> {
        self.signal(RAW_MODE)
    }

    fn disable_raw_mode(&mut self) -> std::io::Result<()> {
        self.signal(LINE_MODE)
    }

    fn columns(&self) -> Option<usize> {
        self.columns
    }
}
