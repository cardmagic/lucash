//! `needs COMMAND "RANGE"`: a command that a script needs on `PATH`, in a
//! version that matches a range. Lucash checks the need, but it never
//! installs a command.

use std::{
    fmt,
    io::{self, ErrorKind},
    path::{Path, PathBuf},
    process::{Command, Stdio},
    thread,
    time::Duration,
};

use crate::version::{Range, Version};

const INSTALL: &str = "with a package manager, such as brew, apt, or mise";

/// One `needs` line: a command name, and a range or empty text.
pub struct Need<'need> {
    /// The name of the command.
    pub name: &'need str,
    /// The range of the version, or empty text for any version.
    pub range: &'need str,
}

/// Where a command search looks.
pub struct Search<'search> {
    /// The value of `PATH`.
    pub path: &'search str,
    /// The folder of a relative or empty entry of `PATH`.
    pub directory: &'search Path,
}

impl Need<'_> {
    /// Checks that the command is on `PATH`, and, for a range, that the
    /// version that `COMMAND --version` gives matches the range. Returns
    /// the error message.
    pub fn check(&self, search: &Search<'_>) -> Result<(), String> {
        let name = self.name;
        let range = if self.range.is_empty() {
            None
        } else {
            Some(Range::parse(self.range).map_err(|reason| format!("{self}: {reason}"))?)
        };
        let path = find(name, search)
            .ok_or_else(|| format!("{self}: {name} is not on PATH; install it {INSTALL}"))?;
        let Some(range) = range else {
            return Ok(());
        };
        let version = self.version(&path, search)?;
        if range.matches(version) {
            return Ok(());
        }
        Err(format!(
            "{self}: {name} --version gives {version}; install a matching version {INSTALL}"
        ))
    }

    /// Runs `COMMAND --version` with no input, and returns the first
    /// version in its standard output, else in its standard error. The
    /// exit status does not matter.
    fn version(&self, path: &Path, search: &Search<'_>) -> Result<Version, String> {
        let name = self.name;
        let output = retry_busy(|| {
            Command::new(path)
                .arg("--version")
                .env("PATH", search.path)
                .current_dir(search.directory)
                .stdin(Stdio::null())
                .output()
        })
        .map_err(|error| format!("{self}: cannot run {name} --version: {error}"))?;
        version_in(&String::from_utf8_lossy(&output.stdout))
            .or_else(|| version_in(&String::from_utf8_lossy(&output.stderr)))
            .ok_or_else(|| {
                format!(
                    "{self}: {name} --version gives no version; remove the range to check only that {name} is on PATH"
                )
            })
    }
}

/// The number of times that a run starts again after its file was busy.
const BUSY_RETRIES: u64 = 5;

/// Runs `run`, and runs it again after a short wait while the system says
/// that the file of the command is busy. A process that another thread
/// starts can hold a new executable open for writing for a moment, and the
/// start of the command then fails with "text file busy".
pub(crate) fn retry_busy<T>(mut run: impl FnMut() -> io::Result<T>) -> io::Result<T> {
    let mut tries = 0;
    loop {
        match run() {
            Err(error) if error.kind() == ErrorKind::ExecutableFileBusy && tries < BUSY_RETRIES => {
                tries += 1;
                thread::sleep(Duration::from_millis(10 * tries));
            }
            result => return result,
        }
    }
}

impl fmt::Display for Need<'_> {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        if self.range.is_empty() {
            return write!(formatter, "needs {}", self.name);
        }
        write!(formatter, "needs {} \"{}\"", self.name, self.range)
    }
}

/// Returns the first version in a text: the first number with two or
/// three parts, such as `1.7` or `1.7.1`. A missing third part is zero.
pub fn version_in(text: &str) -> Option<Version> {
    text.split(|character: char| !character.is_ascii_digit() && character != '.')
        .find_map(version_of_word)
}

/// Returns the version at the start of a word of digits and dots.
fn version_of_word(word: &str) -> Option<Version> {
    let mut parts = word.split('.');
    let major = parts.next().filter(|part| !part.is_empty())?;
    let minor = parts.next().filter(|part| !part.is_empty())?;
    let patch = parts.next().filter(|part| !part.is_empty()).unwrap_or("0");
    Version::parse(&format!("{major}.{minor}.{patch}"))
}

/// Returns the first executable file with the name in a folder of `PATH`.
/// A relative or empty entry starts at the folder of the search.
pub fn find(name: &str, search: &Search<'_>) -> Option<PathBuf> {
    search
        .path
        .split(':')
        .map(|entry| search.directory.join(entry))
        .map(|folder| folder.join(name))
        .find(|candidate| is_executable(candidate))
}

#[cfg(unix)]
fn is_executable(path: &Path) -> bool {
    use std::os::unix::fs::PermissionsExt;
    std::fs::metadata(path)
        .is_ok_and(|metadata| metadata.is_file() && metadata.permissions().mode() & 0o111 != 0)
}

#[cfg(not(unix))]
fn is_executable(path: &Path) -> bool {
    path.is_file()
}
