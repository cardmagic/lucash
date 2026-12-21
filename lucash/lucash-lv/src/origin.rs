//! An origin lists the versions of a source and fetches one of them. git
//! is the origin today. The module proxy can be a second origin.

use std::path::Path;

use crate::{
    cache::Cache,
    resolved::Resolved,
    specifier::Specifier,
    sumdb::{SumLog, module},
    tree,
    version::Version,
};

/// A place that lists the versions of a source and fetches one of them.
pub trait Origin {
    /// Returns each version that a tag of the source gives, with its tag,
    /// from the lowest version to the highest.
    fn versions(&self, specifier: &Specifier) -> Result<Vec<(Version, String)>, String>;

    /// Puts the files of a tag of the source into the new folder `into`,
    /// and returns the commit of the tag.
    fn fetch(&self, specifier: &Specifier, tag: &str, into: &Path) -> Result<String, String>;
}

/// A fetch from an origin into the cache, with a check against the
/// checksum log, if any.
pub struct Intake<'intake> {
    /// The origin.
    pub origin: &'intake dyn Origin,
    /// The cache that gets the files.
    pub cache: &'intake Cache,
    /// The checksum log that must have the hash of the version, if any.
    pub log: Option<&'intake SumLog<'intake>>,
}

impl Intake<'_> {
    /// Fetches a tag into the cache and its index. Only the regular files
    /// outside `.git` go into the cache, and only after the log check.
    pub fn fetch(&self, specifier: &Specifier, tag: &str) -> Result<Resolved, String> {
        let version =
            Version::from_tag(tag).ok_or_else(|| format!("tag {tag} is not a version"))?;
        let staging = self.cache.staging()?;
        let download = staging.path().join("download");
        let commit = self.origin.fetch(specifier, tag, &download)?;
        let files = staging.path().join("files");
        tree::copy(&download, &files)?;
        let extension = if files.join(crate::manifest::WASM_MODULE).is_file()
            && files.join(crate::manifest::MANIFEST).is_file()
        {
            crate::manifest::Manifest::read_extension(&files)?.extension
        } else {
            crate::manifest::Manifest::read(&files)?.extension
        };
        if extension {
            crate::manifest::extension_files(&files)?;
            tree::hash_extension(&files)?;
        }
        if let Some(log) = self.log {
            log.check(
                &module(specifier),
                &format!("v{version}"),
                &tree::hash(&files)?,
            )?;
        }
        let resolved = Resolved {
            version,
            tag: tag.to_owned(),
            commit,
            hash: self.cache.store(&files)?,
            extension,
        };
        self.cache.record(&specifier.source(), &resolved)?;
        Ok(resolved)
    }
}
