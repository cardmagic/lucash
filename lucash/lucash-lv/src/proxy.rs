//! The module proxy origin: `proxy.lucash.org` keeps each published
//! version of a `gh:` package, also after its author moves a tag or
//! deletes the repository.

use std::{collections::BTreeMap, path::Path, process::Command};

use crate::{http, json::Json, origin::Origin, specifier::Specifier, version::Version};

/// A module proxy at a base URL.
pub struct Proxy<'proxy> {
    /// The base URL, such as `https://proxy.lucash.org`.
    pub base: &'proxy str,
}

impl Proxy<'_> {
    /// The URL of the versions of a package: `{base}/gh/{owner}/{repo}/@v`,
    /// in lowercase.
    fn module(&self, specifier: &Specifier) -> String {
        format!(
            "{}/gh/{}/@v",
            self.base.trim_end_matches('/'),
            specifier.path().to_lowercase()
        )
    }
}

impl Origin for Proxy<'_> {
    /// Reads `@v/list`: one `vX.Y.Z` per line.
    fn versions(&self, specifier: &Specifier) -> Result<Vec<(Version, String)>, String> {
        let list = http::text(&format!("{}/list", self.module(specifier)))?
            .ok_or_else(|| format!("the module proxy has no versions of {}", specifier.source()))?;
        let versions: BTreeMap<Version, String> = list
            .lines()
            .map(str::trim)
            .filter_map(|tag| Some((Version::from_tag(tag)?, tag.to_owned())))
            .collect();
        Ok(versions.into_iter().collect())
    }

    /// Reads the commit from `@v/{version}.info`, then unpacks
    /// `@v/{version}.tar` into the folder without its one top folder.
    fn fetch(&self, specifier: &Specifier, tag: &str, into: &Path) -> Result<String, String> {
        let version =
            Version::from_tag(tag).map_or_else(|| tag.to_owned(), |version| format!("v{version}"));
        let module = self.module(specifier);
        let missing = || {
            format!(
                "the module proxy has no version {version} of {}",
                specifier.source()
            )
        };
        let details = http::text(&format!("{module}/{version}.info"))?.ok_or_else(missing)?;
        let commit = Json::parse(&details)
            .ok()
            .and_then(|json| json.get("Commit").and_then(Json::as_str).map(str::to_owned))
            .ok_or_else(|| {
                format!(
                    "the module proxy gave no commit for {version} of {}",
                    specifier.source()
                )
            })?;
        let archive = into.with_extension("tar");
        if !http::save(&format!("{module}/{version}.tar"), &archive)? {
            return Err(missing());
        }
        unpack(&archive, into)?;
        Ok(commit)
    }
}

/// Unpacks a plain tar archive with one top folder into a new folder,
/// without the top folder.
fn unpack(archive: &Path, into: &Path) -> Result<(), String> {
    std::fs::create_dir_all(into).map_err(|error| crate::tree::cannot("write", into, &error))?;
    let output = Command::new("tar")
        .arg("-xf")
        .arg(archive)
        .arg("-C")
        .arg(into)
        .arg("--strip-components=1")
        .output()
        .map_err(|error| format!("cannot run tar: {error}"))?;
    if output.status.success() {
        return Ok(());
    }
    let errors = String::from_utf8_lossy(&output.stderr);
    Err(format!(
        "cannot unpack the archive of the module proxy: {}",
        errors.trim()
    ))
}
