//! Folders and names for temporary files, on each target. WASI has no
//! process id and no temporary folder of the platform, and the standard
//! library panics when a program asks for either one there.

use std::collections::hash_map::RandomState;
use std::ffi::OsString;
use std::hash::BuildHasher;
use std::path::PathBuf;
use std::sync::OnceLock;
use std::time::SystemTime;

/// Returns the folder for temporary files. On WASI it is `TMPDIR`, or `/tmp`
/// without it. On each other target it is the folder of the platform.
pub fn folder() -> PathBuf {
    if cfg!(target_os = "wasi") {
        return wasi_folder(std::env::var_os("TMPDIR"));
    }
    std::env::temp_dir()
}

/// Returns the WASI folder for temporary files: the value of `TMPDIR`, or
/// `/tmp` if the value is missing or empty.
pub fn wasi_folder(tmpdir: Option<OsString>) -> PathBuf {
    tmpdir
        .filter(|value| !value.is_empty())
        .map_or_else(|| PathBuf::from("/tmp"), PathBuf::from)
}

/// Returns a token of this process, the same at each call, for names that
/// two processes must not share. It is the process id where the target has
/// one. WASI has none, so there the token is a random one.
pub fn process_token() -> &'static str {
    static TOKEN: OnceLock<String> = OnceLock::new();
    TOKEN.get_or_init(|| {
        if cfg!(target_os = "wasi") {
            return random_token();
        }
        std::process::id().to_string()
    })
}

/// Returns a new random token. The random keys of the standard hasher come
/// from the random source of the system, so the token needs no other crate.
pub fn random_token() -> String {
    let random = RandomState::new().hash_one(SystemTime::now());
    format!("r{random:016x}")
}
