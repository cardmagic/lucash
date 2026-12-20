//! `lv lucash install VERSION`: a release of lucash in a folder per
//! version, with a link `lucash-VERSION` in the folder for commands.

use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
};

use crate::{
    cache::Cache,
    http,
    settings::{Mode, Settings},
    sha256,
    tree::cannot,
    version::Version,
};

/// The base URL of the release downloads of lucash.
pub const DEFAULT_RELEASES: &str = "https://github.com/lucash-org/lucash/releases/download";

/// The commands of a release, which `lv lucash install` links.
const COMMANDS: [&str; 2] = ["lucash", "lsc"];

/// Returns the target of the release archive for this machine, or `None`
/// if lucash has no release build for it.
pub fn target() -> Option<&'static str> {
    match (std::env::consts::ARCH, std::env::consts::OS) {
        ("aarch64", "macos") => Some("aarch64-apple-darwin"),
        ("x86_64", "macos") => Some("x86_64-apple-darwin"),
        ("aarch64", "linux") => Some("aarch64-unknown-linux-gnu"),
        ("x86_64", "linux") => Some("x86_64-unknown-linux-gnu"),
        _ => None,
    }
}

/// The releases of lucash: where they come from, and where they go.
pub struct Releases<'releases> {
    /// The settings: the network, and the folder for commands.
    pub settings: &'releases Settings,
    /// The base URL of the downloads: `LUCASH_RELEASES`.
    pub base: String,
    /// The data folder of lucash. Each version goes in `versions/VERSION`.
    pub data: PathBuf,
}

impl<'releases> Releases<'releases> {
    /// Reads `LUCASH_RELEASES`, and the data folder from `XDG_DATA_HOME`,
    /// else `HOME`.
    pub fn from_variables(
        settings: &'releases Settings,
        variable: &dyn Fn(&str) -> Option<String>,
    ) -> Result<Self, String> {
        let value = |name: &str| variable(name).filter(|value| !value.is_empty());
        let data = value("XDG_DATA_HOME")
            .map(|folder| PathBuf::from(folder).join("lucash"))
            .or_else(|| value("HOME").map(|home| PathBuf::from(home).join(".local/share/lucash")))
            .ok_or("cannot find the data folder of lucash; set XDG_DATA_HOME or HOME")?;
        let base = value("LUCASH_RELEASES").unwrap_or_else(|| String::from(DEFAULT_RELEASES));
        Ok(Self {
            settings,
            base: base.trim_end_matches('/').to_owned(),
            data,
        })
    }

    /// Installs a version, unless its folder has it, and links its
    /// commands. Returns the lines of the output.
    pub fn install(&self, text: &str) -> Result<String, String> {
        let version = Version::from_tag(text).ok_or_else(|| {
            format!("lv lucash install takes a full version, such as 0.4.0, not \"{text}\"")
        })?;
        let folder = self.data.join("versions").join(version.to_string());
        if !folder.join("lucash").is_file() {
            if self.settings.mode != Mode::Online {
                return Err(format!(
                    "lucash {version} is not installed, and lucash is offline"
                ));
            }
            self.download(version, &folder)?;
        }
        let bin = self
            .settings
            .bin
            .as_deref()
            .ok_or("cannot find the folder for commands; set LUCASH_BIN or HOME")?;
        let names = link_commands(&folder, bin, version)?;
        Ok(format!(
            "installed lucash {version} in {}\nlinked {} in {}\n",
            folder.display(),
            names.join(" and "),
            bin.display()
        ))
    }

    /// Downloads the archive and its sha256, checks the sha256, unpacks
    /// the archive, and then moves the files into the folder.
    fn download(&self, version: Version, folder: &Path) -> Result<(), String> {
        let target = target().ok_or_else(|| {
            let (arch, os) = (std::env::consts::ARCH, std::env::consts::OS);
            format!("lucash has no release build for {os} on {arch}")
        })?;
        let name = format!("lucash-{target}");
        let url = format!("{}/v{version}/{name}", self.base);
        let missing =
            || format!("there is no release of lucash {version} for {target} at {url}.tar.gz");
        let staging = Cache::new(&self.data).staging()?;
        let archive = staging.path().join("archive.tar.gz");
        if !http::save(&format!("{url}.tar.gz"), &archive)? {
            return Err(missing());
        }
        let sums = http::text(&format!("{url}.sha256"))?.ok_or_else(missing)?;
        let expected = sums.split_whitespace().next().unwrap_or_default();
        let bytes = fs::read(&archive).map_err(|error| cannot("read", &archive, &error))?;
        let actual = sha256::hex(&bytes);
        if actual != expected {
            return Err(format!(
                "the archive of lucash {version} has sha256 {actual}, but {name}.sha256 has {expected}"
            ));
        }
        let files = staging.path().join("files");
        unpack(&archive, &files)?;
        if !files.join("lucash").is_file() {
            return Err(format!("the archive of lucash {version} has no lucash"));
        }
        move_folder(&files, folder)
    }
}

/// Unpacks a gzip tar archive into a new folder.
fn unpack(archive: &Path, into: &Path) -> Result<(), String> {
    fs::create_dir_all(into).map_err(|error| cannot("write", into, &error))?;
    let output = Command::new("tar")
        .arg("-xzf")
        .arg(archive)
        .arg("-C")
        .arg(into)
        .output()
        .map_err(|error| format!("cannot run tar: {error}"))?;
    if output.status.success() {
        return Ok(());
    }
    let errors = String::from_utf8_lossy(&output.stderr);
    Err(format!(
        "cannot unpack the archive of lucash: {}",
        errors.trim()
    ))
}

/// Moves the files to the folder of the version, in place of an old
/// folder that has no `lucash`.
fn move_folder(files: &Path, folder: &Path) -> Result<(), String> {
    if folder.exists() {
        fs::remove_dir_all(folder).map_err(|error| cannot("write", folder, &error))?;
    }
    if let Some(parent) = folder.parent() {
        fs::create_dir_all(parent).map_err(|error| cannot("write", parent, &error))?;
    }
    fs::rename(files, folder).map_err(|error| cannot("write", folder, &error))
}

/// Links `NAME-VERSION` in the folder for commands to each command of the
/// release, and returns the names of the links.
fn link_commands(folder: &Path, bin: &Path, version: Version) -> Result<Vec<String>, String> {
    fs::create_dir_all(bin).map_err(|error| cannot("write", bin, &error))?;
    let versions = folder.parent().unwrap_or(folder);
    COMMANDS
        .iter()
        .filter(|command| folder.join(command).is_file())
        .map(|command| {
            let name = format!("{command}-{version}");
            link(&folder.join(command), &bin.join(&name), versions)?;
            Ok(name)
        })
        .collect()
}

/// Makes a symlink. It replaces a symlink into the versions folder, but no
/// other file.
#[cfg(unix)]
fn link(target: &Path, path: &Path, versions: &Path) -> Result<(), String> {
    match fs::read_link(path) {
        Ok(old) if old.starts_with(versions) => {
            fs::remove_file(path).map_err(|error| cannot("write", path, &error))?;
        }
        Err(_error) if fs::symlink_metadata(path).is_err() => {}
        Ok(_) | Err(_) => {
            return Err(format!(
                "{} exists, and lv did not write it",
                path.display()
            ));
        }
    }
    std::os::unix::fs::symlink(target, path).map_err(|error| cannot("write", path, &error))
}

#[cfg(not(unix))]
fn link(_target: &Path, path: &Path, _versions: &Path) -> Result<(), String> {
    Err(format!(
        "cannot link {}: lv lucash install needs a unix system",
        path.display()
    ))
}
