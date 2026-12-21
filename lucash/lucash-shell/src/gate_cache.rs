//! The cache of the gate: lucash keeps the result of each check that
//! passed, so a second run of the same files does not check them again.
//!
//! Each entry is a file in the folder `gate` of the cache folder. Its name
//! is the sha256 of the lucash version, the level, the path of the file,
//! and the sha256 of its text. Each line of the entry holds the sha256 of
//! a file that the check read, and the path of that file, in the form of
//! `sha256sum`. A missing file has the word `missing` in place of the
//! sha256. An entry counts only if each of these files has the same
//! sha256 now.

use std::path::{Path, PathBuf};

use lsc::{Diagnostic, Level, Script};
use lucash_lv::{settings::Settings, sha256};

/// The text that a missing file has in place of its sha256.
const MISSING: &str = "missing";

/// The folder of the entries of the gate.
pub struct GateCache {
    folder: PathBuf,
}

impl GateCache {
    /// Returns the cache in the cache folder of the process, or `None` if
    /// the process has no cache folder.
    pub fn from_process() -> Option<Self> {
        let settings = Settings::from_process().ok()?;
        Some(Self::in_folder(&settings.cache))
    }

    /// Returns the cache in a cache folder.
    pub fn in_folder(cache: &Path) -> Self {
        Self {
            folder: cache.join("gate"),
        }
    }

    /// Returns `true` if the entry exists and each file in it has the same
    /// sha256 now.
    fn passed(&self, entry: &str) -> bool {
        let Ok(text) = std::fs::read_to_string(self.folder.join(entry)) else {
            return false;
        };
        text.lines().all(|line| {
            line.split_once("  ")
                .is_some_and(|(hash, path)| file_hash(Path::new(path)) == hash)
        })
    }

    /// Writes an entry with the sha256 of each file. A cache that lucash
    /// cannot write only costs a second check, so a write error is not an
    /// error of the gate.
    fn record(&self, entry: &str, files: &[PathBuf]) {
        let lines = files
            .iter()
            .map(|path| format!("{}  {}\n", file_hash(path), path.display()))
            .collect::<Vec<String>>()
            .concat();
        let token = lucash_lv::temporary::process_token();
        let staged = self.folder.join(format!("{entry}.{token}"));
        let written = std::fs::create_dir_all(&self.folder)
            .and_then(|()| std::fs::write(&staged, lines))
            .and_then(|()| std::fs::rename(&staged, self.folder.join(entry)));
        if written.is_err() {
            let _ = std::fs::remove_file(staged);
        }
    }
}

/// Returns the errors of a script at a level. A cache entry that passed
/// gives no errors without a check. Else `check` gives the errors, and a
/// check without errors goes into the cache.
pub fn checked(
    script: &Script<'_>,
    level: Level,
    cache: Option<&GateCache>,
    check: &mut dyn FnMut(&Script<'_>) -> Vec<Diagnostic>,
) -> Vec<Diagnostic> {
    let entry = entry(script, level);
    if cache.is_some_and(|cache| cache.passed(&entry)) {
        return Vec::new();
    }
    let diagnostics = check(script);
    if let Some(cache) = cache.filter(|_cache| diagnostics.is_empty()) {
        cache.record(&entry, &lsc::dependencies(script));
    }
    diagnostics
}

/// Returns the name of the entry of a script at a level.
fn entry(script: &Script<'_>, level: Level) -> String {
    let key = format!(
        "lucash gate v2\n{}\n{}\n{}\n{}\n{}\n",
        env!("CARGO_PKG_VERSION"),
        lucash_lv::std_library::digest(),
        level.name(),
        script.path.display(),
        sha256::hex(script.source.as_bytes())
    );
    sha256::hex(key.as_bytes())
}

/// Returns the sha256 of a file, or `missing` if lucash cannot read it.
fn file_hash(path: &Path) -> String {
    std::fs::read(path).map_or_else(|_error| String::from(MISSING), |bytes| sha256::hex(&bytes))
}
