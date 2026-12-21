//! Path cache

use crate::{error, variables};
use std::path::{Path, PathBuf};

/// A cache of paths associated with names.
#[derive(Clone, Default)]
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
pub struct PathCache {
    /// The cache itself.
    cache: std::collections::HashMap<String, CachedPath>,
    /// The number of paths added so far, which orders the entries.
    #[cfg_attr(feature = "serde", serde(default))]
    added: u64,
}

/// A path in a [`PathCache`].
#[derive(Clone, Debug)]
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[cfg_attr(feature = "serde", serde(from = "SavedPath"))]
pub struct CachedPath {
    path: PathBuf,
    order: u64,
    hits: usize,
    origin: CachedOrigin,
}

/// How the shell came to cache a path.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
pub enum CachedOrigin {
    /// The path was given, as with `hash -p`.
    #[default]
    Given,
    /// A search of PATH found the path.
    Searched,
    /// A search of PATH found the path at or after a relative entry that names the working
    /// directory, so the working directory comes first each time the shell takes the path.
    SearchedPastWorkingDir,
}

/// A [`CachedPath`] as a snapshot holds it: a bare path in a snapshot from before the
/// cache kept its order, hits, and origin.
#[cfg(feature = "serde")]
#[derive(serde::Deserialize)]
#[serde(untagged)]
enum SavedPath {
    Entry {
        path: PathBuf,
        order: u64,
        hits: usize,
        origin: CachedOrigin,
    },
    Bare(PathBuf),
}

#[cfg(feature = "serde")]
impl From<SavedPath> for CachedPath {
    fn from(saved: SavedPath) -> Self {
        match saved {
            SavedPath::Entry {
                path,
                order,
                hits,
                origin,
            } => Self {
                path,
                order,
                hits,
                origin,
            },
            SavedPath::Bare(path) => Self {
                path,
                order: 0,
                hits: 0,
                origin: CachedOrigin::Searched,
            },
        }
    }
}

impl CachedPath {
    /// Returns the path.
    pub fn path(&self) -> &Path {
        &self.path
    }

    /// Returns how the shell came to cache the path.
    pub const fn origin(&self) -> CachedOrigin {
        self.origin
    }

    /// Returns how many times the shell has run a command by this path.
    pub const fn hits(&self) -> usize {
        self.hits
    }
}

impl PathCache {
    /// Clears all elements from the cache.
    pub fn reset(&mut self) {
        self.cache.clear();
    }

    /// Returns the path associated with the given name.
    ///
    /// # Arguments
    ///
    /// * `name` - The name to lookup.
    pub fn get<S: AsRef<str>>(&self, name: S) -> Option<PathBuf> {
        self.cache
            .get(name.as_ref())
            .map(|entry| entry.path.clone())
    }

    /// Sets the path associated with the given name.
    ///
    /// # Arguments
    ///
    /// * `name` - The name to set.
    /// * `path` - The path to associate with the name.
    pub fn set<T: Into<String>>(&mut self, name: T, path: PathBuf) {
        self.set_with_origin(name, path, CachedOrigin::Given);
    }

    /// Sets the path associated with the given name, and how the shell came to it.
    ///
    /// # Arguments
    ///
    /// * `name` - The name to set.
    /// * `path` - The path to associate with the name.
    /// * `origin` - How the shell came to the path.
    pub fn set_with_origin<T: Into<String>>(
        &mut self,
        name: T,
        path: PathBuf,
        origin: CachedOrigin,
    ) {
        self.added += 1;
        let order = self.added;
        self.cache.insert(
            name.into(),
            CachedPath {
                path,
                order,
                hits: 0,
                origin,
            },
        );
    }

    /// Returns the entry of the given name.
    ///
    /// # Arguments
    ///
    /// * `name` - The name to look up.
    pub fn entry(&self, name: &str) -> Option<&CachedPath> {
        self.cache.get(name)
    }

    /// Returns the path associated with the given name, and counts a hit on it.
    ///
    /// # Arguments
    ///
    /// * `name` - The name to look up.
    pub fn hit<S: AsRef<str>>(&mut self, name: S) -> Option<PathBuf> {
        let entry = self.cache.get_mut(name.as_ref())?;
        entry.hits += 1;
        Some(entry.path.clone())
    }

    /// Returns the names and the paths of the cache, in the order they were added.
    pub fn entries(&self) -> Vec<(&str, &CachedPath)> {
        let mut entries: Vec<_> = self
            .cache
            .iter()
            .map(|(name, entry)| (name.as_str(), entry))
            .collect();
        entries.sort_by_key(|(name, entry)| (entry.order, *name));
        entries
    }

    /// Projects the cache into a shell value.
    pub fn to_value(&self) -> Result<variables::ShellValue, error::Error> {
        let pairs = self
            .cache
            .iter()
            .map(|(k, v)| (Some(k.to_owned()), v.path.to_string_lossy().to_string()))
            .collect::<Vec<_>>();

        variables::ShellValue::associative_array_from_literals(variables::ArrayLiteral(pairs))
    }

    /// Removes the path associated with the given name, if there is one.
    /// Returns whether or not an entry was removed.
    ///
    /// # Arguments
    ///
    /// * `name` - The name to remove.
    pub fn unset<S: AsRef<str>>(&mut self, name: S) -> bool {
        self.cache.remove(name.as_ref()).is_some()
    }
}

#[cfg(test)]
#[allow(clippy::panic_in_result_fn, reason = "assertions in a fallible test")]
mod tests {
    #[cfg(feature = "serde")]
    #[test]
    fn a_cache_saved_with_bare_paths_loads() -> anyhow::Result<()> {
        use super::{CachedOrigin, PathBuf, PathCache};
        let saved = serde_json::json!({ "cache": { "ls": "/bin/ls", "cat": "/bin/cat" } });
        let cache: PathCache = serde_json::from_value(saved)?;
        assert_eq!(cache.get("ls"), Some(PathBuf::from("/bin/ls")));
        let entries = cache.entries();
        let names: Vec<_> = entries.iter().map(|(name, _)| *name).collect();
        assert_eq!(names, ["cat", "ls"]);
        let searched =
            |(_, entry): &(&str, &super::CachedPath)| entry.origin() == CachedOrigin::Searched;
        assert!(entries.iter().all(searched));
        Ok(())
    }
}
