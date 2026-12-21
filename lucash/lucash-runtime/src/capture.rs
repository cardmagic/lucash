//! Temporary files for captured function output.

use std::{
    path::PathBuf,
    sync::atomic::{AtomicU64, Ordering},
};

/// Returns a new path for the output of one call.
pub fn output_path() -> PathBuf {
    static CALLS: AtomicU64 = AtomicU64::new(0);
    let call = CALLS.fetch_add(1, Ordering::Relaxed);
    let token = lucash_lv::temporary::process_token();
    lucash_lv::temporary::folder().join(format!("lucash-output-{token}-{call}"))
}
