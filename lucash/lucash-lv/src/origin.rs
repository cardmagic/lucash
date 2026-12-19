//! An origin lists the versions of a source and fetches one of them. git
//! is the origin today. The module proxy can be a second origin.

use std::path::Path;

use crate::{cache::Cache, resolved::Resolved, specifier::Specifier, tree, version::Version};

/// A place that lists the versions of a source and fetches one of them.
pub trait Origin {
    /// Returns each version that a tag of the source gives, with its tag,
    /// from the lowest version to the highest.
    fn versions(&self, specifier: &Specifier) -> Result<Vec<(Version, String)>, String>;

    /// Puts the files of a tag of the source into the new folder `into`,
    /// and returns the commit of the tag.
    fn fetch(&self, specifier: &Specifier, tag: &str, into: &Path) -> Result<String, String>;
}

/// Fetches a tag from an origin into the cache and its index. Only the
/// regular files outside `.git` go into the cache.
pub fn fetch_into_cache(
    origin: &dyn Origin,
    cache: &Cache,
    specifier: &Specifier,
    tag: &str,
) -> Result<Resolved, String> {
    let version = Version::from_tag(tag).ok_or_else(|| format!("tag {tag} is not a version"))?;
    let staging = cache.staging()?;
    let download = staging.path().join("download");
    let commit = origin.fetch(specifier, tag, &download)?;
    let files = staging.path().join("files");
    tree::copy(&download, &files)?;
    let resolved = Resolved {
        version,
        tag: tag.to_owned(),
        commit,
        hash: cache.store(&files)?,
    };
    cache.record(&specifier.source(), &resolved)?;
    Ok(resolved)
}
