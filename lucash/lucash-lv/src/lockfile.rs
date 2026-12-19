//! `lucash.lock`: the resolved version of each package specifier.

use std::{
    collections::BTreeMap,
    fmt::Write as _,
    path::{Path, PathBuf},
};

use crate::{
    cache::write_whole,
    resolved::{Resolved, quoted},
};

/// The name of the lockfile.
pub const LOCK_FILE: &str = "lucash.lock";

const HEADER: &str = "# lucash.lock: lucash and lv write this file. Do not edit it.\nversion = 1\n";

/// A lockfile.
#[derive(Clone, Debug)]
pub struct Lockfile {
    path: PathBuf,
    packages: BTreeMap<String, Resolved>,
}

impl Lockfile {
    /// Reads `lucash.lock` in a folder. A missing file has no packages.
    pub fn load(folder: &Path) -> Result<Self, String> {
        let path = folder.join(LOCK_FILE);
        let packages = match std::fs::read_to_string(&path) {
            Ok(text) => {
                packages(&text).map_err(|message| format!("{}: {message}", path.display()))?
            }
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => BTreeMap::new(),
            Err(error) => return Err(crate::tree::cannot("read", &path, &error)),
        };
        Ok(Self { path, packages })
    }

    /// The path of the file.
    pub fn path(&self) -> &Path {
        &self.path
    }

    /// Returns the version of a package specifier.
    pub fn get(&self, package: &str) -> Option<&Resolved> {
        self.packages.get(package)
    }

    /// Sets the version of a package specifier.
    pub fn insert(&mut self, package: &str, resolved: Resolved) {
        self.packages.insert(package.to_owned(), resolved);
    }

    /// Removes a package specifier. Returns `false` if it was not there.
    pub fn remove(&mut self, package: &str) -> bool {
        self.packages.remove(package).is_some()
    }

    /// Returns each package specifier with its version, in order of the
    /// specifier.
    pub fn packages(&self) -> impl Iterator<Item = (&str, &Resolved)> {
        self.packages
            .iter()
            .map(|(package, resolved)| (package.as_str(), resolved))
    }

    /// Writes the file.
    pub fn save(&self) -> Result<(), String> {
        let mut text = String::from(HEADER);
        for (package, resolved) in &self.packages {
            let _ = write!(
                text,
                "\n[[package]]\nspecifier = {}\n{}",
                quoted(package),
                resolved.to_toml()
            );
        }
        write_whole(&self.path, &text)
    }
}

fn packages(text: &str) -> Result<BTreeMap<String, Resolved>, String> {
    let table: toml::Table = text
        .parse()
        .map_err(|error: toml::de::Error| error.to_string())?;
    if let Some(version) = table
        .get("version")
        .filter(|version| version.as_integer() != Some(1))
    {
        return Err(format!("unknown lockfile version {version}; update lucash"));
    }
    let entries = table
        .get("package")
        .and_then(toml::Value::as_array)
        .map_or(&[][..], Vec::as_slice);
    entries
        .iter()
        .zip(1..)
        .map(|(entry, number)| {
            package(entry).map_err(|message| format!("package {number}: {message}"))
        })
        .collect()
}

fn package(entry: &toml::Value) -> Result<(String, Resolved), String> {
    let table = entry.as_table().ok_or("it is not a table")?;
    let specifier = table
        .get("specifier")
        .and_then(toml::Value::as_str)
        .ok_or("there is no text \"specifier\"")?;
    Ok((specifier.to_owned(), Resolved::from_table(table)?))
}
