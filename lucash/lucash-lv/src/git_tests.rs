use std::fs;

use crate::{
    cache::Cache,
    git::Git,
    origin::{Intake, Origin},
    specifier::Specifier,
    test_mirror::Mirror,
    tree,
    version::Version,
};

const RETRY: &str = "github.com/acme/retry";

fn retry_mirror() -> Mirror {
    let mirror = Mirror::new();
    mirror.publish(RETRY, "v1.0.0", &[("mod.lsh", "one\n")]);
    mirror.publish(RETRY, "v1.2.0", &[("mod.lsh", "two\n")]);
    mirror.publish(RETRY, "1.3.0", &[("mod.lsh", "three\n")]);
    mirror.publish(RETRY, "v2.0.0-rc.1", &[("mod.lsh", "rc\n")]);
    mirror.publish(RETRY, "latest", &[("mod.lsh", "latest\n")]);
    mirror
}

fn retry() -> Specifier {
    Specifier::parse("gh:acme/retry@^1").unwrap()
}

#[test]
fn the_versions_of_a_source_come_from_its_version_tags() {
    let mirror = retry_mirror();
    let base = mirror.base();

    let versions = Git {
        mirror: Some(&base),
    }
    .versions(&retry())
    .unwrap();

    assert_eq!(
        versions,
        [
            (Version::parse("1.0.0").unwrap(), String::from("v1.0.0")),
            (Version::parse("1.2.0").unwrap(), String::from("v1.2.0")),
            (Version::parse("1.3.0").unwrap(), String::from("1.3.0")),
        ]
    );
}

#[test]
fn a_source_that_does_not_exist_is_an_error_with_its_url() {
    let mirror = Mirror::new();
    let base = mirror.base();

    let error = Git {
        mirror: Some(&base),
    }
    .versions(&retry())
    .unwrap_err();

    assert!(
        error.starts_with(&format!(
            "cannot list the tags of file://{base}/github.com/acme/retry: "
        )),
        "{error}"
    );
}

#[test]
fn a_fetch_puts_the_files_of_the_tag_in_the_cache_and_the_index() {
    let mirror = retry_mirror();
    let base = mirror.base();
    let cache_folder = tempfile::tempdir().unwrap();
    let cache = Cache::new(cache_folder.path());

    let git = Git {
        mirror: Some(&base),
    };
    let resolved = Intake {
        origin: &git,
        cache: &cache,
        log: None,
    }
    .fetch(&retry(), "v1.2.0")
    .unwrap();

    let package = cache.package(&resolved.hash);
    assert_eq!(
        fs::read_to_string(package.join("mod.lsh")).unwrap(),
        "two\n"
    );
    assert_eq!(tree::files(&package).unwrap(), ["mod.lsh"]);
    assert_eq!(resolved.hash, tree::hash(&package).unwrap());
    assert_eq!(resolved.version, Version::parse("1.2.0").unwrap());
    assert_eq!(resolved.tag, "v1.2.0");
    assert_eq!(resolved.commit.len(), 40);
    assert_eq!(cache.versions(RETRY), [resolved]);
    assert!(
        fs::read_dir(cache_folder.path().join("staging"))
            .unwrap()
            .next()
            .is_none()
    );
}

#[test]
fn a_fetch_of_a_tag_that_does_not_exist_is_an_error() {
    let mirror = retry_mirror();
    let base = mirror.base();
    let cache_folder = tempfile::tempdir().unwrap();
    let cache = Cache::new(cache_folder.path());

    let git = Git {
        mirror: Some(&base),
    };
    let error = Intake {
        origin: &git,
        cache: &cache,
        log: None,
    }
    .fetch(&retry(), "v9.0.0")
    .unwrap_err();

    assert!(
        error.starts_with(&format!(
            "cannot fetch tag v9.0.0 of file://{base}/github.com/acme/retry: "
        )),
        "{error}"
    );
}
