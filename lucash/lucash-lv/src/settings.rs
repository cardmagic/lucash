//! The settings of lucash and lv: the cache folder, the network, a git
//! mirror, and the folder for commands.

use std::{
    path::PathBuf,
    sync::atomic::{AtomicBool, Ordering},
};

static OFFLINE: AtomicBool = AtomicBool::new(false);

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
        })
    }

    /// Reads the settings from the environment of the process.
    pub fn from_process() -> Result<Self, String> {
        Self::from_variables(|name| std::env::var(name).ok())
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
