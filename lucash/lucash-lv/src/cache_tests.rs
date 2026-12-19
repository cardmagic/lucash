use std::fs;

use crate::{cache::Cache, resolved::Resolved, tree, tree_tests::write_files, version::Version};

const SHA: &str = "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef";

fn resolved(version: &str, sha256: &str) -> Resolved {
    Resolved {
        version: Version::parse(version).unwrap(),
        tag: format!("v{version}"),
        commit: String::from("89abcdef0123456789abcdef0123456789abcdef"),
        sha256: sha256.to_owned(),
    }
}

#[test]
fn a_stored_tree_moves_to_the_folder_of_its_hash() {
    let root = tempfile::tempdir().unwrap();
    let cache = Cache::new(root.path());
    let staging = cache.staging().unwrap();
    write_files(staging.path(), &[("mod.lsh", "one\n")]);
    let expected = tree::hash(staging.path()).unwrap();

    let sha256 = cache.store(staging.path()).unwrap();

    assert_eq!(sha256, expected);
    assert!(cache.has(&sha256));
    assert_eq!(
        fs::read_to_string(cache.package(&sha256).join("mod.lsh")).unwrap(),
        "one\n"
    );
    assert_eq!(
        cache.package(&sha256),
        root.path().join("packages").join(&sha256)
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

    let sha256 = cache.store(first.path()).unwrap();

    assert_eq!(cache.store(second.path()).unwrap(), sha256);
    assert!(cache.has(&sha256));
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
    let sha256 = cache.store(staging.path()).unwrap();

    cache
        .record("github.com/acme/retry", &resolved("1.4.0", &sha256))
        .unwrap();
    cache
        .record("github.com/acme/retry", &resolved("1.5.0", SHA))
        .unwrap();

    assert_eq!(
        cache.versions("github.com/acme/retry"),
        [resolved("1.4.0", &sha256)]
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
        ("sha256", "../../etc", "\"sha256\" is not a sha256 hash"),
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
