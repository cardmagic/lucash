use std::fs;

use crate::{cache::Cache, resolved::Resolved, tree, tree_tests::write_files, version::Version};

const SHA: &str = "sha256:0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef";

fn resolved(version: &str, hash: &str) -> Resolved {
    Resolved {
        version: Version::parse(version).unwrap(),
        tag: format!("v{version}"),
        commit: String::from("89abcdef0123456789abcdef0123456789abcdef"),
        extension: false,
        hash: hash.to_owned(),
    }
}

#[test]
fn a_stored_tree_moves_to_the_folder_of_its_hash() {
    let root = tempfile::tempdir().unwrap();
    let cache = Cache::new(root.path());
    let staging = cache.staging().unwrap();
    write_files(staging.path(), &[("mod.lsh", "one\n")]);
    let expected = tree::hash(staging.path()).unwrap();

    let hash = cache.store(staging.path()).unwrap();

    assert_eq!(hash, expected);
    assert!(cache.has(&hash));
    assert_eq!(
        fs::read_to_string(cache.package(&hash).join("mod.lsh")).unwrap(),
        "one\n"
    );
    assert_eq!(
        cache.package(&hash),
        root.path()
            .join("packages")
            .join(format!("sha256-{}", hash.strip_prefix("sha256:").unwrap()))
    );
}

#[test]
fn a_second_store_of_the_same_content_keeps_the_first_copy() {
    let root = tempfile::tempdir().unwrap();
    let cache = Cache::new(root.path());
    let first = cache.staging().unwrap();
    let second = cache.staging().unwrap();
    write_files(first.path(), &[("mod.lsh", "one\n")]);
    write_files(second.path(), &[("mod.lsh", "one\n")]);

    let hash = cache.store(first.path()).unwrap();

    assert_eq!(cache.store(second.path()).unwrap(), hash);
    assert!(cache.has(&hash));
}

#[test]
fn a_staging_folder_goes_away_when_it_drops() {
    let root = tempfile::tempdir().unwrap();
    let cache = Cache::new(root.path());
    let staging = cache.staging().unwrap();
    let path = staging.path().to_path_buf();
    write_files(&path, &[("mod.lsh", "one\n")]);

    drop(staging);

    assert!(!path.exists());
}

#[test]
fn the_index_lists_each_recorded_version_that_the_cache_has() {
    let root = tempfile::tempdir().unwrap();
    let cache = Cache::new(root.path());
    let staging = cache.staging().unwrap();
    write_files(staging.path(), &[("mod.lsh", "one\n")]);
    let hash = cache.store(staging.path()).unwrap();

    cache
        .record("github.com/acme/retry", &resolved("1.4.0", &hash))
        .unwrap();
    cache
        .record("github.com/acme/retry", &resolved("1.5.0", SHA))
        .unwrap();

    assert_eq!(
        cache.versions("github.com/acme/retry"),
        [resolved("1.4.0", &hash)]
    );
    assert_eq!(cache.versions("github.com/acme/log"), []);
}

#[test]
fn a_resolved_version_round_trips_through_toml() {
    let original = resolved("1.4.0", SHA);
    let table: toml::Table = original.to_toml().parse().unwrap();

    assert_eq!(Resolved::from_table(&table), Ok(original));
}

#[test]
fn a_resolved_version_with_bad_fields_is_an_error() {
    let good = resolved("1.4.0", SHA).to_toml();
    for (field, bad, message) in [
        (
            "hash",
            "../../etc",
            "\"hash\" is not sha256: and 64 hex digits",
        ),
        (
            "hash",
            "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef",
            "\"hash\" is not sha256: and 64 hex digits",
        ),
        ("commit", "main", "\"commit\" is not a commit hash"),
        ("tag", "v9.9.9", "\"tag\" does not give version 1.4.0"),
        ("version", "one", "\"version\" is not a version"),
    ] {
        let text: String = good
            .lines()
            .map(|line| {
                if line.starts_with(&format!("{field} =")) {
                    format!("{field} = \"{bad}\"\n")
                } else {
                    format!("{line}\n")
                }
            })
            .collect();
        let table: toml::Table = text.parse().unwrap();

        assert_eq!(Resolved::from_table(&table), Err(String::from(message)));
    }
    let table: toml::Table = "version = \"1.4.0\"\n".parse().unwrap();
    assert_eq!(
        Resolved::from_table(&table),
        Err(String::from("there is no text \"tag\""))
    );
}
