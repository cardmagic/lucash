//! The global cache: each fetched version once, in a folder named by its
//! hash, and an index of the versions of each source.
//!
//! The folder of the hash `sha256:<hex>` is `packages/sha256-<hex>`, because
//! a file name on Windows cannot have a colon.

use std::{
    fs,
    path::{Path, PathBuf},
    sync::atomic::{AtomicU64, Ordering},
    time::{SystemTime, UNIX_EPOCH},
};

use crate::{
    resolved::Resolved,
    temporary,
    tree::{self, cannot},
};

static NEXT_STAGING: AtomicU64 = AtomicU64::new(0);

/// The cache folder.
#[derive(Clone, Debug)]
pub struct Cache {
    root: PathBuf,
}

/// A new empty folder in the cache. It goes away when it drops.
#[derive(Debug)]
pub struct Staging {
    path: PathBuf,
}

impl Staging {
    /// The path of the folder.
    pub fn path(&self) -> &Path {
        &self.path
    }
}

impl Drop for Staging {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.path);
    }
}

impl Cache {
    /// Returns the cache in a folder.
    pub fn new(root: &Path) -> Self {
        Self {
            root: root.to_path_buf(),
        }
    }

    /// The folder of the package with a hash.
    pub fn package(&self, hash: &str) -> PathBuf {
        self.root.join("packages").join(hash.replace(':', "-"))
    }

    /// Returns `true` if the cache has the package with a hash.
    pub fn has(&self, hash: &str) -> bool {
        self.package(hash).is_dir()
    }

    /// Returns a new empty folder in the cache.
    pub fn staging(&self) -> Result<Staging, String> {
        let nanoseconds = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .map_or(0, |time| time.as_nanos());
        let number = NEXT_STAGING.fetch_add(1, Ordering::Relaxed);
        let name = format!("{}-{number}-{nanoseconds}", temporary::process_token());
        let path = self.root.join("staging").join(name);
        fs::create_dir_all(&path).map_err(|error| cannot("write", &path, &error))?;
        Ok(Staging { path })
    }

    /// Moves the files of a folder to the folder of their hash, and returns
    /// the hash. Only a complete copy gets the name of its hash, so a
    /// folder of the cache always holds the files of its hash.
    pub fn store(&self, files: &Path) -> Result<String, String> {
        let hash = tree::hash(files)?;
        self.store_hashed(files, hash)
    }

    /// Moves a private staged tree under its already checked digest.
    pub(crate) fn store_hashed(&self, files: &Path, hash: String) -> Result<String, String> {
        let target = self.package(&hash);
        if target.is_dir() {
            return Ok(hash);
        }
        let packages = self.root.join("packages");
        fs::create_dir_all(&packages).map_err(|error| cannot("write", &packages, &error))?;
        match fs::rename(files, &target) {
            Ok(()) => Ok(hash),
            Err(_error) if target.is_dir() => Ok(hash),
            Err(error) => Err(cannot("write", &target, &error)),
        }
    }

    /// Adds a version of a source, such as `github.com/acme/retry`, to the
    /// index.
    pub fn record(&self, source: &str, resolved: &Resolved) -> Result<(), String> {
        let folder = self.root.join("index").join(source);
        let path = folder.join(format!("{}.toml", resolved.version));
        fs::create_dir_all(&folder).map_err(|error| cannot("write", &folder, &error))?;
        write_whole(&path, &resolved.to_toml())
    }

    /// Returns each version of a source that the index lists and the cache
    /// has.
    pub fn versions(&self, source: &str) -> Vec<Resolved> {
        let Ok(entries) = fs::read_dir(self.root.join("index").join(source)) else {
            return Vec::new();
        };
        entries
            .filter_map(|entry| fs::read_to_string(entry.ok()?.path()).ok())
            .filter_map(|text| Resolved::from_table(&text.parse().ok()?).ok())
            .filter(|resolved| self.has(&resolved.hash))
            .collect()
    }
}

/// Writes a file through a second file and a rename, so that a reader
/// never sees half of it.
pub fn write_whole(path: &Path, text: &str) -> Result<(), String> {
    let mut partial = path.as_os_str().to_owned();
    partial.push(format!(".{}.partial", temporary::process_token()));
    let partial = PathBuf::from(partial);
    fs::write(&partial, text).map_err(|error| cannot("write", &partial, &error))?;
    fs::rename(&partial, path).map_err(|error| cannot("write", path, &error))
}
