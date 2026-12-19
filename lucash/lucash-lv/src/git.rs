//! The network: the `git` command lists the tags of a source and fetches
//! one tag. git's own settings apply, such as `url.<base>.insteadOf` and
//! credential helpers.

use std::{collections::BTreeMap, path::Path, process::Command};

use crate::{origin::Origin, specifier::Specifier, version::Version};

/// The git origin: the host of a source, or a git mirror.
pub struct Git<'git> {
    /// The base of a git mirror that replaces each host, if any.
    pub mirror: Option<&'git str>,
}

impl Origin for Git<'_> {
    /// Lists the tags with `git ls-remote`. If two tags give one version,
    /// the tag with `v` wins.
    fn versions(&self, specifier: &Specifier) -> Result<Vec<(Version, String)>, String> {
        let url = specifier.url(self.mirror);
        let listing = git(&["ls-remote", "--tags", "--refs", &url])
            .map_err(|reason| format!("cannot list the tags of {url}: {reason}"))?;
        let mut tags: Vec<&str> = listing
            .lines()
            .filter_map(|line| line.split_once("\trefs/tags/"))
            .map(|(_commit, tag)| tag)
            .collect();
        tags.sort_by_key(|tag| tag.starts_with('v'));
        let versions: BTreeMap<Version, String> = tags
            .into_iter()
            .filter_map(|tag| Some((Version::from_tag(tag)?, tag.to_owned())))
            .collect();
        Ok(versions.into_iter().collect())
    }

    /// Clones the tag without its history.
    fn fetch(&self, specifier: &Specifier, tag: &str, into: &Path) -> Result<String, String> {
        let url = specifier.url(self.mirror);
        clone_tag(&url, tag, into)
            .map_err(|reason| format!("cannot fetch tag {tag} of {url}: {reason}"))
    }
}

/// Clones one tag without its history, and returns its commit. The files
/// keep the bytes of the repository: a user setting such as
/// `core.autocrlf` must not change the tree hash, which the checksum log
/// computes from an archive made on a server with LF line ends.
fn clone_tag(url: &str, tag: &str, into: &Path) -> Result<String, String> {
    let folder = into.to_string_lossy();
    git(&[
        "-c",
        "advice.detachedHead=false",
        "-c",
        "core.autocrlf=false",
        "-c",
        "core.eol=lf",
        "clone",
        "--quiet",
        "--depth",
        "1",
        "--branch",
        tag,
        url,
        &folder,
    ])?;
    let commit = git(&["-C", &folder, "rev-parse", "HEAD"])?;
    Ok(commit.trim().to_owned())
}

/// Runs git, and returns its output, or the last line of its errors.
fn git(arguments: &[&str]) -> Result<String, String> {
    let output = Command::new("git")
        .args(arguments)
        .env("GIT_TERMINAL_PROMPT", "0")
        .output()
        .map_err(|error| format!("cannot run git: {error}"))?;
    if output.status.success() {
        return Ok(String::from_utf8_lossy(&output.stdout).into_owned());
    }
    let errors = String::from_utf8_lossy(&output.stderr);
    Err(errors
        .lines()
        .rev()
        .find(|line| !line.trim().is_empty())
        .map_or_else(|| output.status.to_string(), |line| line.trim().to_owned()))
}
