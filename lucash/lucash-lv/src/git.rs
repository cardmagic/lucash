//! The network: the `git` command lists the tags of a source and fetches
//! one tag. git's own settings apply, such as `url.<base>.insteadOf` and
//! credential helpers.

use std::{collections::BTreeMap, path::Path, process::Command};

use crate::{cache::Cache, resolved::Resolved, specifier::Specifier, tree, version::Version};

/// Returns each version that a tag of the source gives, with its tag, from
/// the lowest version to the highest. If two tags give one version, the
/// tag with `v` wins.
pub fn versions(
    specifier: &Specifier,
    mirror: Option<&str>,
) -> Result<Vec<(Version, String)>, String> {
    let url = specifier.url(mirror);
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

/// A fetch of a source into the cache.
pub struct Fetch<'fetch> {
    /// The cache that gets the files.
    pub cache: &'fetch Cache,
    /// The source.
    pub specifier: &'fetch Specifier,
    /// The base of a git mirror, if any.
    pub mirror: Option<&'fetch str>,
}

impl Fetch<'_> {
    /// Fetches a tag into the cache and its index.
    pub fn tag(&self, tag: &str) -> Result<Resolved, String> {
        let version =
            Version::from_tag(tag).ok_or_else(|| format!("tag {tag} is not a version"))?;
        let url = self.specifier.url(self.mirror);
        let staging = self.cache.staging()?;
        let clone = staging.path().join("clone");
        let commit = clone_tag(&url, tag, &clone)
            .map_err(|reason| format!("cannot fetch tag {tag} of {url}: {reason}"))?;
        let files = staging.path().join("files");
        tree::copy(&clone, &files)?;
        let resolved = Resolved {
            version,
            tag: tag.to_owned(),
            commit,
            hash: self.cache.store(&files)?,
        };
        self.cache.record(&self.specifier.source(), &resolved)?;
        Ok(resolved)
    }
}

/// Clones one tag without its history, and returns its commit.
fn clone_tag(url: &str, tag: &str, into: &Path) -> Result<String, String> {
    let folder = into.to_string_lossy();
    git(&[
        "-c",
        "advice.detachedHead=false",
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
