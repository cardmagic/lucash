//! The outcomes report of lucash: one line for each test case, with the outcome
//! that the comparison gave. `scripts/lucash/test/compat-measure-test.sh` tests it.

use crate::reporting::TestCaseSetResults;
use std::io::Write;

/// Writes `pass`, `fail`, or `skip`, the set name, and the case name for each case,
/// then a `total` line. A `known_failure` marker does not change the outcome.
pub(crate) fn write_outcomes<W: Write>(
    results: &[TestCaseSetResults],
    mut writer: W,
) -> std::io::Result<()> {
    let mut total = 0;
    for set in results {
        let set_name = set.name.as_deref().unwrap_or("");
        for case in &set.test_case_results {
            let outcome = match (case.skip, case.success) {
                (true, _) => "skip",
                (false, true) => "pass",
                (false, false) => "fail",
            };
            let case_name = case.name.as_deref().unwrap_or("");
            writeln!(writer, "{outcome}\t{set_name}\t{case_name}")?;
            total += 1;
        }
    }
    writeln!(writer, "total\t{total}")
}
