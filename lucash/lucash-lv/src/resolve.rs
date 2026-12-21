//! Resolution: from a package specifier to the files of one version,
//! through `lucash.lock`, the vendor folder, the cache, and the network.

use std::path::{Path, PathBuf};

use crate::{
    cache::Cache,
    extension_manifest::{ExtensionSnapshot, read_package},
    git::Git,
    lockfile::Lockfile,
    manifest,
    origin::{Intake, Origin},
    proxy::Proxy,
    resolved::Resolved,
    retract::{Retractions, pick},
    settings::{Mode, Settings},
    specifier::Specifier,
    sumdb::SumLog,
    version::Version,
};

/// The folder of the vendored copies, in the project folder.
pub const VENDOR: &str = "lucash_modules";

/// A resolver for the imports of one file.
pub struct Resolver<'resolver> {
    /// The settings.
    pub settings: &'resolver Settings,
    /// The folder of the `lucash.lock` of the import, if it has one.
    pub lock: Option<&'resolver Path>,
}

/// One version of a package and its folder.
#[derive(Clone, Debug)]
pub struct Package {
    /// The version.
    pub resolved: Resolved,
    /// The folder with its files.
    pub folder: PathBuf,
    pub(crate) manifest: manifest::Manifest,
    pub(crate) snapshot: Option<ExtensionSnapshot>,
}

impl Package {
    /// A manifest checked for consistency with the package kind.
    pub const fn manifest(&self) -> &manifest::Manifest {
        &self.manifest
    }

    pub(crate) fn checked(resolved: Resolved, folder: PathBuf) -> Result<Self, String> {
        let folder = if resolved.extension {
            std::path::absolute(&folder).map_err(|error| error.to_string())?
        } else {
            folder
        };
        let (manifest, snapshot) = read_package(&folder, &resolved)?;
        Ok(Self {
            resolved,
            folder,
            manifest,
            snapshot,
        })
    }
}

pub use crate::module_resolution::{ResolvedModule, require_script};

impl Resolver<'_> {
    /// Returns the version and the folder of a package. A locked version
    /// comes from the vendor folder, the cache, or its tag, in that order.
    /// With a lockfile, a new specifier gets the newest matching tag, and
    /// the lockfile records it. Without one, a cached match comes first.
    pub fn package(&self, specifier: &Specifier) -> Result<Package, String> {
        let Some(folder) = self.lock else {
            return self.choose(specifier, Choice::Cached);
        };
        let mut lockfile = Lockfile::load(folder)?;
        if let Some(resolved) = lockfile.get(specifier.package()) {
            return self.locked(specifier, resolved.clone(), folder);
        }
        let package = self.choose(specifier, Choice::Newest)?;
        if self.settings.mode != Mode::ReadOnly {
            lockfile.insert(specifier.package(), package.resolved.clone());
            lockfile.save()?;
        }
        Ok(package)
    }

    /// Returns the newest matching version of a package, without a
    /// lockfile. Offline, it is the newest matching version in the cache.
    pub fn latest(&self, specifier: &Specifier) -> Result<Package, String> {
        self.choose(specifier, Choice::Newest)
    }

    /// Returns the cache of the settings.
    pub fn cache(&self) -> Cache {
        Cache::new(&self.settings.cache)
    }

    fn in_cache(&self, resolved: Resolved, retractions: &Retractions) -> Result<Package, String> {
        let folder = self.cache().package(&resolved.hash);
        if let Some(package) = retractions.verified(&resolved) {
            return Ok(package.clone());
        }
        Package::checked(resolved, folder)
    }

    fn choose(&self, specifier: &Specifier, choice: Choice) -> Result<Package, String> {
        let online = self.settings.mode == Mode::Online;
        if online && choice == Choice::Newest {
            return self.newest(specifier);
        }
        let retractions = self.cached_retractions(specifier);
        let cached = self
            .cache()
            .versions(&specifier.source())
            .into_iter()
            .filter(|resolved| specifier.range().matches(resolved.version))
            .filter(|resolved| !retractions.covers(resolved.version))
            .max_by_key(|resolved| resolved.version);
        match cached {
            Some(resolved) => self.in_cache(resolved, &retractions),
            None if online => self.newest(specifier),
            None => Err(self.missing()),
        }
    }

    /// Asks the network for the highest matching tag that the highest
    /// version does not retract. A version that the cache has needs no
    /// fetch.
    fn newest(&self, specifier: &Specifier) -> Result<Package, String> {
        let versions = self.origin(specifier).versions(specifier)?;
        let retractions = self.retractions(specifier, &versions)?;
        let (version, tag) = pick(specifier, versions, &retractions)?;
        let resolved = self.known_or_fetched(specifier, version, &tag)?;
        self.in_cache(resolved, &retractions)
    }

    /// Returns a version from the index of the cache, else from its tag.
    pub fn known_or_fetched(
        &self,
        specifier: &Specifier,
        version: Version,
        tag: &str,
    ) -> Result<Resolved, String> {
        let cache = self.cache();
        let known = cache
            .versions(&specifier.source())
            .into_iter()
            .find(|resolved| resolved.version == version && resolved.tag == tag);
        known.map_or_else(|| self.fetch(specifier, &cache, tag), Ok)
    }

    fn locked(
        &self,
        specifier: &Specifier,
        resolved: Resolved,
        project: &Path,
    ) -> Result<Package, String> {
        let vendored = vendor_folder(project, specifier, resolved.version);
        if vendored.is_dir() {
            self.check_cache_kind(specifier, &resolved)?;
            return Package::checked(resolved, vendored);
        }
        self.cached_package(specifier, &resolved)
    }

    /// Returns the authenticated cache folder of a locked version.
    pub fn cached(&self, specifier: &Specifier, resolved: &Resolved) -> Result<PathBuf, String> {
        Ok(self.cached_package(specifier, resolved)?.folder)
    }

    fn cached_package(
        &self,
        specifier: &Specifier,
        resolved: &Resolved,
    ) -> Result<Package, String> {
        self.check_cache_kind(specifier, resolved)?;
        let cache = self.cache();
        if cache.has(&resolved.hash) {
            return Package::checked(resolved.clone(), cache.package(&resolved.hash));
        }
        if self.settings.mode != Mode::Online {
            return Err(self.missing());
        }
        let fetched = self.fetch(specifier, &cache, &resolved.tag)?;
        if fetched.hash != resolved.hash {
            return Err(format!(
                "tag {} of {} has hash {}, but lucash.lock has {}",
                resolved.tag,
                specifier.source(),
                fetched.hash,
                resolved.hash
            ));
        }
        if fetched.extension != resolved.extension {
            return Err("extension kind differs between fetched package and lock".into());
        }
        Package::checked(resolved.clone(), cache.package(&resolved.hash))
    }

    fn check_cache_kind(&self, specifier: &Specifier, resolved: &Resolved) -> Result<(), String> {
        if self
            .cache()
            .versions(&specifier.source())
            .iter()
            .any(|known| known.hash == resolved.hash && known.extension != resolved.extension)
        {
            return Err("extension kind differs between cache and lock; remove the stale package entry and run lv sync".into());
        }
        Ok(())
    }

    /// The origin of a package: the module proxy for a `gh:` specifier
    /// that is not private, else git or the git mirror of the settings.
    pub fn origin(&self, specifier: &Specifier) -> Box<dyn Origin + '_> {
        match self.settings.proxy.as_deref() {
            Some(base)
                if specifier.is_github() && !self.settings.is_private(&specifier.source()) =>
            {
                Box::new(Proxy { base })
            }
            Some(_) | None => Box::new(Git {
                mirror: self.settings.git_mirror.as_deref(),
            }),
        }
    }

    fn fetch(&self, specifier: &Specifier, cache: &Cache, tag: &str) -> Result<Resolved, String> {
        let origin = self.origin(specifier);
        let log = self.log(specifier);
        Intake {
            origin: &*origin,
            cache,
            log: log.as_ref(),
        }
        .fetch(specifier, tag)
    }

    /// The checksum log of a `gh:` specifier that is not private, if the
    /// log is on.
    fn log(&self, specifier: &Specifier) -> Option<SumLog<'_>> {
        let base = self.settings.sumdb.as_deref()?;
        let checked = specifier.is_github() && !self.settings.is_private(&specifier.source());
        checked.then(|| SumLog {
            base,
            key: &self.settings.sumdb_key,
            cache: &self.settings.cache,
        })
    }

    fn missing(&self) -> String {
        let hint = match self.settings.mode {
            Mode::ReadOnly => "; run `lv sync`",
            Mode::Online | Mode::Offline => ", and lucash is offline; run `lv sync` while online",
        };
        format!("the package is not in the cache{hint}")
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Choice {
    Newest,
    Cached,
}

/// Returns the folder of the vendored copy of a version:
/// `lucash_modules/<host>/<path>@<version>` in the project folder.
pub fn vendor_folder(project: &Path, specifier: &Specifier, version: Version) -> PathBuf {
    project
        .join(VENDOR)
        .join(format!("{}@{version}", specifier.source()))
}

/// Returns the folder of the lockfile for the files of a folder: the
/// project folder, unless the project is in the cache.
pub fn lock_folder(folder: &Path, settings: &Settings) -> Option<PathBuf> {
    let project = manifest::project(folder)?;
    let project = std::fs::canonicalize(&project).unwrap_or(project);
    let cache =
        std::fs::canonicalize(&settings.cache).unwrap_or_else(|_error| settings.cache.clone());
    (!project.starts_with(cache)).then_some(project)
}
