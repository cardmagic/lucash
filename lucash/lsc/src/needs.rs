//! `needs` lines: lsc checks the range of each one. It does not look for
//! the command, because the command is on the machine that runs the
//! script.

use lucash_lv::version::Range;

use crate::Diagnostic;

/// Returns an error for each `needs` line with a range that is not valid,
/// at the `"` before the range.
pub fn check(file: &str, source: &str) -> Vec<Diagnostic> {
    source
        .lines()
        .zip(1..)
        .filter_map(|(line, number)| {
            let need = lucash_syntax::needs::parse(line)?;
            let range = need.range?;
            let reason = Range::parse(range).err()?;
            let message = format!("needs {} \"{range}\": {reason}", need.name);
            Some(Diagnostic::at(file, number, need.range_column, message).in_source())
        })
        .collect()
}
