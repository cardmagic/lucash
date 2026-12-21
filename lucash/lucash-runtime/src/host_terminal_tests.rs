use std::io::Write;
use std::sync::{Arc, Mutex, PoisonError};

use brush_interactive::vt::Terminal;

use crate::host_terminal::{LINE_MODE, RAW_MODE, RawHostTerminal, host_terminal};

#[derive(Clone, Default)]
struct Recorder(Arc<Mutex<Vec<u8>>>);

impl Recorder {
    fn text(&self) -> String {
        let bytes = self.0.lock().unwrap_or_else(PoisonError::into_inner);
        String::from_utf8_lossy(&bytes).into_owned()
    }
}

impl Write for Recorder {
    fn write(&mut self, buf: &[u8]) -> std::io::Result<usize> {
        self.0
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .extend_from_slice(buf);
        Ok(buf.len())
    }

    fn flush(&mut self) -> std::io::Result<()> {
        Ok(())
    }
}

fn terminal(columns: Option<&str>) -> (RawHostTerminal, Recorder) {
    let recorder = Recorder::default();
    let terminal = RawHostTerminal::new(columns, Box::new(recorder.clone()));
    (terminal, recorder)
}

#[test]
fn raw_mode_tells_the_host_to_send_each_key() {
    let (mut terminal, recorder) = terminal(None);

    assert!(terminal.enable_raw_mode().is_ok());

    assert_eq!(recorder.text(), RAW_MODE);
}

#[test]
fn the_end_of_raw_mode_tells_the_host_to_edit_lines() {
    let (mut terminal, recorder) = terminal(None);

    assert!(terminal.enable_raw_mode().is_ok());
    assert!(terminal.disable_raw_mode().is_ok());

    assert_eq!(recorder.text(), format!("{RAW_MODE}{LINE_MODE}"));
}

#[test]
fn the_signals_are_operating_system_commands() {
    assert!(RAW_MODE.starts_with("\x1b]") && RAW_MODE.ends_with('\x07'));
    assert!(LINE_MODE.starts_with("\x1b]") && LINE_MODE.ends_with('\x07'));
    assert_ne!(RAW_MODE, LINE_MODE);
}

#[test]
fn the_width_comes_from_columns() {
    assert_eq!(terminal(Some("120")).0.columns(), Some(120));
}

#[test]
fn a_width_over_the_largest_terminal_is_unknown() {
    assert_eq!(terminal(Some("4096")).0.columns(), Some(4096));
    assert_eq!(terminal(Some("100000000000")).0.columns(), None);
}

#[test]
fn a_width_that_is_not_a_positive_number_is_unknown() {
    assert_eq!(terminal(None).0.columns(), None);
    assert_eq!(terminal(Some("wide")).0.columns(), None);
    assert_eq!(terminal(Some("0")).0.columns(), None);
}

#[test]
fn there_is_a_host_terminal_only_on_wasi_where_brush_has_no_vt_terminal() {
    crate::set_hooks();

    assert_eq!(host_terminal().is_some(), cfg!(target_os = "wasi"));
}
