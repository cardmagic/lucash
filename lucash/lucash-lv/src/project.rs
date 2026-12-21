//! The project commands of lv: add, remove, lock, sync, and vendor.

use std::{
    collections::{BTreeSet, VecDeque},
    fmt::Write as _,
    path::{Path, PathBuf},
};

use crate::{
    cache::Cache,
    lockfile::Lockfile,
    manifest::{self, MANIFEST, Manifest},
    resolve::{Package, Resolver, vendor_folder},
    settings::Settings,
    specifier::Specifier,
    tree::{self, cannot},
};

/// The output of a project command, and its warnings.
#[derive(Debug, Default)]
pub struct Outcome {
    /// The output.
    pub output: String,
    /// The warnings, such as a locked version that its author retracted.
    pub warnings: Vec<String>,
}

/// A project: the folder of `lucash.toml` and `lucash.lock`.
pub struct Project {
    folder: PathBuf,
    settings: Settings,
}

impl Project {
    /// Returns the project of a folder: the nearest folder with a
    /// `lucash.toml`.
    pub fn find(directory: &Path, settings: Settings) -> Result<Self, String> {
        let folder = manifest::project(directory).ok_or_else(|| {
            format!(
                "there is no {MANIFEST} in {} or a parent folder",
                directory.display()
            )
        })?;
        Ok(Self { folder, settings })
    }

    /// Returns the project of a folder, or a new project in the folder.
    pub fn find_or_new(directory: &Path, settings: Settings) -> Self {
        let folder = manifest::project(directory).unwrap_or_else(|| directory.to_path_buf());
        Self { folder, settings }
    }

    fn resolver(&self) -> Resolver<'_> {
        Resolver {
            settings: &self.settings,
            lock: Some(&self.folder),
        }
    }

    /// Adds a package to `[dependencies]` and locks it. A specifier without
    /// a range gets `^` and its version.
    pub fn add(&self, text: &str) -> Result<String, String> {
        let specifier = Specifier::parse(text)?;
        if specifier.file().is_some() {
            return Err(String::from(
                "lv add takes a package, not a file of a package",
            ));
        }
        let package = self.resolver().package(&specifier)?;
        let ranged = if specifier.package().contains('@') {
            specifier.package().to_owned()
        } else {
            self.relock(&specifier, &package)?
        };
        manifest::set_dependency(&self.folder, specifier.name(), &ranged)?;
        self.locked_packages()?;
        let version = package.resolved.version;
        Ok(format!(
            "added {} = \"{ranged}\" ({version})",
            specifier.name()
        ))
    }

    /// Moves the lock entry of a specifier without a range to the
    /// specifier with `^` and its version, and returns that specifier.
    fn relock(&self, specifier: &Specifier, package: &Package) -> Result<String, String> {
        let ranged = format!("{}@^{}", specifier.package(), package.resolved.version);
        let mut lockfile = Lockfile::load(&self.folder)?;
        lockfile.remove(specifier.package());
        lockfile.insert(&ranged, package.resolved.clone());
        lockfile.save()?;
        Ok(ranged)
    }

    /// Removes a package from `[dependencies]` and from the lockfile.
    pub fn remove(&self, name: &str) -> Result<String, String> {
        let manifest = Manifest::read(&self.folder)?;
        let text = manifest
            .dependencies
            .get(name)
            .ok_or_else(|| format!("{MANIFEST} has no dependency named {name}"))?;
        manifest::remove_dependency(&self.folder, name)?;
        let key = Specifier::parse(text).map_or_else(
            |_error| text.clone(),
            |specifier| specifier.package().to_owned(),
        );
        let mut lockfile = Lockfile::load(&self.folder)?;
        lockfile.remove(&key);
        lockfile.save()?;
        Ok(format!("removed {name}"))
    }

    /// Locks each dependency and each dependency of its packages. A locked
    /// version stays. Returns the lines `specifier = version`, and a
    /// warning for each locked version that its author retracted.
    pub fn lock(&self) -> Result<Outcome, String> {
        let packages = self.locked_packages()?;
        let resolver = self.resolver();
        let output = packages
            .iter()
            .fold(String::new(), |mut lines, (key, package)| {
                let _ = writeln!(lines, "{key} = {}", package.resolved.version);
                lines
            });
        let warnings = packages
            .iter()
            .filter_map(|(key, package)| {
                let specifier = Specifier::parse(key).ok()?;
                resolver.retraction_warning(key, &specifier, &package.resolved)
            })
            .collect();
        Ok(Outcome { output, warnings })
    }

    /// Locks each dependency and each dependency of its packages, and
    /// returns each package specifier with its package.
    fn locked_packages(&self) -> Result<Vec<(String, Package)>, String> {
        let roots = Manifest::read(&self.folder)?.dependencies.into_values();
        let resolver = self.resolver();
        walk(roots, |specifier| resolver.package(specifier))
    }

    /// Locks the dependencies, then puts each locked package in the cache.
    /// Returns the count of locked packages and the warnings of the lock.
    pub fn sync(&self) -> Result<(usize, Vec<String>), String> {
        let warnings = self.lock()?.warnings;
        let lockfile = Lockfile::load(&self.folder)?;
        let resolver = self.resolver();
        for (key, resolved) in lockfile.packages() {
            let specifier = Specifier::parse(key).map_err(about(key))?;
            resolver.cached(&specifier, resolved).map_err(about(key))?;
        }
        Ok((lockfile.packages().count(), warnings))
    }

    /// Syncs, then copies each locked package from the cache into
    /// `lucash_modules`. Returns the count of locked packages and the
    /// warnings of the lock.
    pub fn vendor(&self) -> Result<(usize, Vec<String>), String> {
        let (count, warnings) = self.sync()?;
        let lockfile = Lockfile::load(&self.folder)?;
        let cache = Cache::new(&self.settings.cache);
        for (key, resolved) in lockfile.packages() {
            let specifier = Specifier::parse(key).map_err(about(key))?;
            let target = vendor_folder(&self.folder, &specifier, resolved.version);
            if target.exists() {
                std::fs::remove_dir_all(&target)
                    .map_err(|error| cannot("write", &target, &error))?;
            }
            tree::copy(&cache.package(&resolved.hash), &target)?;
        }
        Ok((count, warnings))
    }
}

/// Resolves each specifier, and each dependency of its package, once.
/// Returns each package specifier with its package, in order.
pub fn walk(
    roots: impl IntoIterator<Item = String>,
    resolve: impl Fn(&Specifier) -> Result<Package, String>,
) -> Result<Vec<(String, Package)>, String> {
    let mut queue: VecDeque<String> = roots.into_iter().collect();
    let mut seen = BTreeSet::new();
    let mut found = Vec::new();
    while let Some(text) = queue.pop_front() {
        if !seen.insert(text.clone()) {
            continue;
        }
        let specifier = Specifier::parse(&text).map_err(about(&text))?;
        let package = resolve(&specifier).map_err(about(&text))?;
        let manifest = if package.resolved.extension {
            Manifest::read_extension(&package.folder)?
        } else {
            Manifest::read(&package.folder)?
        };
        queue.extend(manifest.dependencies.into_values());
        found.push((specifier.package().to_owned(), package));
    }
    found.sort_by(|first, second| first.0.cmp(&second.0));
    Ok(found)
}

/// Puts the specifier in front of an error.
fn about(specifier: &str) -> impl Fn(String) -> String + '_ {
    move |reason| format!("\"{specifier}\": {reason}")
}
