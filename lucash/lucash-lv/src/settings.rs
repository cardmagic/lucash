//! The settings of lucash and lv: the cache folder, the network, a git
//! mirror, and the folder for commands.

use crate::head::SUM_KEY;

use std::{
    path::PathBuf,
    sync::atomic::{AtomicBool, Ordering},
};

static OFFLINE: AtomicBool = AtomicBool::new(false);

/// The module proxy that `gh:` packages use by default.
pub const DEFAULT_PROXY: &str = "https://proxy.lucash.org";

/// The checksum log that `gh:` packages use by default.
pub const DEFAULT_SUMDB: &str = "https://sum.lucash.org";

/// How lucash can get a package.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Mode {
    /// Fetch from the network when the cache does not have the package,
    /// and write `lucash.lock`.
    Online,
    /// Never use the network. Write `lucash.lock`.
    Offline,
    /// Never use the network, and never write: what `lsc` does.
    ReadOnly,
}

/// The settings that the variables give.
#[derive(Clone, Debug)]
pub struct Settings {
    /// The cache folder.
    pub cache: PathBuf,
    /// How lucash can get a package.
    pub mode: Mode,
    /// The base of a git mirror that replaces each host, if any:
    /// `LUCASH_GIT_MIRROR`.
    pub git_mirror: Option<String>,
    /// The folder for the commands that `lv tool install` writes, if any.
    pub bin: Option<PathBuf>,
    /// The base URL of the module proxy for `gh:` packages, if any:
    /// `LUCASH_PROXY`, and `None` for `direct`.
    pub proxy: Option<String>,
    /// The globs of the private sources: `LUCASH_PRIVATE`.
    pub private: Vec<String>,
    /// The base URL of the checksum log, if any: `LUCASH_SUMDB`, and
    /// `None` for `off`.
    pub sumdb: Option<String>,
    /// The public key of the checksum log, in base64: `LUCASH_SUMDB_KEY`,
    /// else the key of `sum.lucash.org`.
    pub sumdb_key: String,
}

/// Turns off the network for the rest of the process: the `--offline`
/// flag.
pub fn go_offline() {
    OFFLINE.store(true, Ordering::Relaxed);
}

impl Settings {
    /// Reads the settings from variables. `variable` returns the value of a
    /// variable, if it is set.
    pub fn from_variables(variable: impl Fn(&str) -> Option<String>) -> Result<Self, String> {
        let value = |name: &str| variable(name).filter(|value| !value.is_empty());
        let home = value("HOME").map(PathBuf::from);
        let cache = value("LUCASH_CACHE")
            .map(PathBuf::from)
            .or_else(|| value("XDG_CACHE_HOME").map(|folder| PathBuf::from(folder).join("lucash")))
            .or_else(|| home.as_ref().map(|home| home.join(".cache/lucash")))
            .ok_or("cannot find the package cache; set LUCASH_CACHE or HOME")?;
        let offline = OFFLINE.load(Ordering::Relaxed)
            || value("LUCASH_OFFLINE").is_some_and(|flag| flag != "0");
        Ok(Self {
            cache,
            mode: if offline { Mode::Offline } else { Mode::Online },
            git_mirror: value("LUCASH_GIT_MIRROR"),
            bin: value("LUCASH_BIN")
                .map(PathBuf::from)
                .or_else(|| home.map(|home| home.join(".local/bin"))),
            proxy: url_or_off(value("LUCASH_PROXY"), DEFAULT_PROXY, "direct"),
            sumdb: url_or_off(value("LUCASH_SUMDB"), DEFAULT_SUMDB, "off"),
            sumdb_key: value("LUCASH_SUMDB_KEY").unwrap_or_else(|| String::from(SUM_KEY)),
            private: value("LUCASH_PRIVATE")
                .map(|globs| {
                    globs
                        .split(',')
                        .map(str::trim)
                        .filter(|glob| !glob.is_empty())
                        .map(str::to_owned)
                        .collect()
                })
                .unwrap_or_default(),
        })
    }

    /// Reads the settings from the environment of the process.
    pub fn from_process() -> Result<Self, String> {
        Self::from_variables(|name| std::env::var(name).ok())
    }

    /// Returns `true` if a source, such as `github.com/acme/retry`, matches
    /// a glob of `LUCASH_PRIVATE`. A glob matches the start of the source,
    /// one part per `/`, and `*` matches any characters in one part. Case
    /// does not matter.
    pub fn is_private(&self, source: &str) -> bool {
        let source = source.to_lowercase();
        let parts: Vec<&str> = source.split('/').collect();
        self.private.iter().any(|glob| {
            let glob = glob.to_lowercase();
            let globs: Vec<&str> = glob.trim_matches('/').split('/').collect();
            globs.len() <= parts.len()
                && globs
                    .iter()
                    .zip(&parts)
                    .all(|(pattern, part)| part_matches(pattern, part))
        })
    }

    /// Returns the settings without the network and without writes.
    #[must_use]
    pub fn read_only(self) -> Self {
        Self {
            mode: Mode::ReadOnly,
            ..self
        }
    }
}

/// Returns the URL of a setting: the default when it is not set, and
/// `None` for the word that turns it off.
fn url_or_off(value: Option<String>, default: &str, off: &str) -> Option<String> {
    match value {
        Some(word) if word == off => None,
        Some(url) => Some(url),
        None => Some(default.to_owned()),
    }
}

/// Returns `true` if a glob matches one part of a path. `*` matches any
/// characters, and each other character matches itself.
fn part_matches(glob: &str, part: &str) -> bool {
    let mut pieces = glob.split('*');
    let first = pieces.next().unwrap_or_default();
    let Some(mut rest) = part.strip_prefix(first) else {
        return false;
    };
    let pieces: Vec<&str> = pieces.collect();
    let Some((last, middle)) = pieces.split_last() else {
        return rest.is_empty();
    };
    for piece in middle {
        let Some(after) = rest.find(piece).and_then(|at| rest.get(at + piece.len()..)) else {
            return false;
        };
        rest = after;
    }
    rest.ends_with(last)
}
