use std::{fs, path::Path};

use crate::{
    cache::Cache,
    origin::{Intake, Origin},
    specifier::Specifier,
    tree,
    tree_tests::write_files,
    version::Version,
};

/// An origin that writes fixed files, as a module proxy could.
struct Fixed;

impl Origin for Fixed {
    fn versions(&self, _specifier: &Specifier) -> Result<Vec<(Version, String)>, String> {
        Ok(vec![(
            Version::parse("1.0.0").unwrap(),
            String::from("v1.0.0"),
        )])
    }

    fn fetch(&self, _specifier: &Specifier, tag: &str, into: &Path) -> Result<String, String> {
        write_files(into, &[("mod.lsh", tag), (".git/HEAD", "x\n")]);
        Ok("0".repeat(40))
    }
}

#[test]
fn a_fetch_from_any_origin_stores_its_regular_files_and_records_the_version() {
    let cache_folder = tempfile::tempdir().unwrap();
    let cache = Cache::new(cache_folder.path());
    let specifier = Specifier::parse("gh:acme/retry@^1").unwrap();

    let resolved = Intake {
        origin: &Fixed,
        cache: &cache,
        log: None,
    }
    .fetch(&specifier, "v1.0.0")
    .unwrap();

    let package = cache.package(&resolved.hash);
    assert_eq!(tree::files(&package).unwrap(), ["mod.lsh"]);
    assert_eq!(
        fs::read_to_string(package.join("mod.lsh")).unwrap(),
        "v1.0.0"
    );
    assert_eq!(resolved.commit, "0".repeat(40));
    assert_eq!(cache.versions("github.com/acme/retry"), [resolved]);
}

#[test]
fn a_tag_that_is_not_a_version_is_an_error() {
    let cache_folder = tempfile::tempdir().unwrap();
    let cache = Cache::new(cache_folder.path());
    let specifier = Specifier::parse("gh:acme/retry@^1").unwrap();

    assert_eq!(
        Intake {
            origin: &Fixed,
            cache: &cache,
            log: None
        }
        .fetch(&specifier, "latest"),
        Err(String::from("tag latest is not a version"))
    );
}
