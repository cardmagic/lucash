//! Retractions: `retract` in `[package]` of the `lucash.toml` of the
//! highest version that matches a range. The range skips a retracted
//! version, but a locked version stays.

use crate::{
    extension_manifest::verify_extension,
    manifest::Manifest,
    resolve::Resolver,
    resolved::Resolved,
    settings::Mode,
    specifier::Specifier,
    version::{Range, Version},
};

/// The ranges of the versions that the author of a package retracts.
#[derive(Default)]
pub struct Retractions {
    ranges: Vec<Range>,
    verified_extension: Option<Resolved>,
}

impl Retractions {
    /// An exact marked cache version already verified during this selection.
    pub fn verified(&self, resolved: &Resolved) -> bool {
        self.verified_extension.as_ref() == Some(resolved)
    }

    /// Returns `true` if a range of the retractions matches the version.
    pub fn covers(&self, version: Version) -> bool {
        self.ranges.iter().any(|range| range.matches(version))
    }
}

impl Resolver<'_> {
    /// Returns the retractions of the highest version in a list of versions
    /// and tags that matches the range of the specifier. The resolution
    /// takes that version unless it retracts itself, so a version that the
    /// cache does not have comes from its origin.
    pub fn retractions(
        &self,
        specifier: &Specifier,
        versions: &[(Version, String)],
    ) -> Result<Retractions, String> {
        let Some((version, tag)) = versions
            .iter()
            .filter(|(version, _tag)| specifier.range().matches(*version))
            .max_by_key(|(version, _tag)| *version)
        else {
            return Ok(Retractions::default());
        };
        let resolved = self.known_or_fetched(specifier, *version, tag)?;
        self.retractions_in(&resolved)
    }

    /// Returns the retractions of the highest version in the cache that
    /// matches the range of the specifier, without the network.
    pub fn cached_retractions(&self, specifier: &Specifier) -> Retractions {
        self.cache()
            .versions(&specifier.source())
            .into_iter()
            .filter(|resolved| specifier.range().matches(resolved.version))
            .max_by_key(|resolved| resolved.version)
            .and_then(|resolved| self.retractions_in(&resolved).ok())
            .unwrap_or_default()
    }

    fn retractions_in(&self, resolved: &Resolved) -> Result<Retractions, String> {
        let folder = self.cache().package(&resolved.hash);
        verify_extension(&folder, resolved)?;
        let manifest = if resolved.extension {
            Manifest::read_extension(&folder)?
        } else {
            Manifest::read(&folder)?
        };
        Ok(Retractions {
            ranges: manifest.retract,
            verified_extension: resolved.extension.then(|| resolved.clone()),
        })
    }

    /// Returns a warning if the highest version that matches the range
    /// retracts a locked version. Online, the origin lists the versions.
    /// Without the network, the cache answers. A failure gives no warning.
    pub fn retraction_warning(
        &self,
        key: &str,
        specifier: &Specifier,
        resolved: &Resolved,
    ) -> Option<String> {
        let retractions = if self.settings.mode == Mode::Online {
            let versions = self.origin(specifier).versions(specifier).ok()?;
            self.retractions(specifier, &versions).ok()?
        } else {
            self.cached_retractions(specifier)
        };
        retractions.covers(resolved.version).then(|| {
            format!(
                "{key} locks {}, and its author retracted it; to take another version, run lv remove and lv add",
                resolved.version
            )
        })
    }
}

/// Returns the highest version and tag that match the range of a
/// specifier and that the retractions do not cover.
pub fn pick(
    specifier: &Specifier,
    versions: Vec<(Version, String)>,
    retractions: &Retractions,
) -> Result<(Version, String), String> {
    let matching: Vec<(Version, String)> = versions
        .into_iter()
        .filter(|(version, _tag)| specifier.range().matches(*version))
        .collect();
    let any_match = !matching.is_empty();
    matching
        .into_iter()
        .filter(|(version, _tag)| !retractions.covers(*version))
        .max_by_key(|(version, _tag)| *version)
        .ok_or_else(|| {
            let (range, source) = (specifier.range().text(), specifier.source());
            if any_match {
                format!("each version of {source} that matches {range} is retracted")
            } else {
                format!("no tag of {source} matches {range}")
            }
        })
}
