use std::fs;

use crate::{lockfile::Lockfile, resolved::Resolved, version::Version};

const SHA: &str = "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef";
const COMMIT: &str = "89abcdef0123456789abcdef0123456789abcdef";

fn resolved(version: &str) -> Resolved {
    Resolved {
        version: Version::parse(version).unwrap(),
        tag: format!("v{version}"),
        commit: COMMIT.to_owned(),
        sha256: SHA.to_owned(),
    }
}

#[test]
fn a_missing_lockfile_has_no_packages() {
    let folder = tempfile::tempdir().unwrap();

    let lockfile = Lockfile::load(folder.path()).unwrap();

    assert_eq!(lockfile.packages().count(), 0);
    assert_eq!(lockfile.path(), folder.path().join("lucash.lock"));
}

#[test]
fn a_saved_lockfile_lists_each_package_in_order_of_its_specifier() {
    let folder = tempfile::tempdir().unwrap();
    let mut lockfile = Lockfile::load(folder.path()).unwrap();
    lockfile.insert("gh:acme/retry@^1", resolved("1.4.0"));
    lockfile.insert("git:repo.example.com/team/log@~2.1", resolved("2.1.3"));
    lockfile.insert("gh:acme/deploy@1", resolved("1.0.0"));

    lockfile.save().unwrap();

    assert_eq!(
        fs::read_to_string(folder.path().join("lucash.lock")).unwrap(),
        format!(
            "# lucash.lock: lucash and lv write this file. Do not edit it.\n\
             version = 1\n\
             \n\
             [[package]]\n\
             specifier = \"gh:acme/deploy@1\"\n\
             version = \"1.0.0\"\ntag = \"v1.0.0\"\ncommit = \"{COMMIT}\"\nsha256 = \"{SHA}\"\n\
             \n\
             [[package]]\n\
             specifier = \"gh:acme/retry@^1\"\n\
             version = \"1.4.0\"\ntag = \"v1.4.0\"\ncommit = \"{COMMIT}\"\nsha256 = \"{SHA}\"\n\
             \n\
             [[package]]\n\
             specifier = \"git:repo.example.com/team/log@~2.1\"\n\
             version = \"2.1.3\"\ntag = \"v2.1.3\"\ncommit = \"{COMMIT}\"\nsha256 = \"{SHA}\"\n"
        )
    );
}

#[test]
fn a_saved_lockfile_loads_again() {
    let folder = tempfile::tempdir().unwrap();
    let mut lockfile = Lockfile::load(folder.path()).unwrap();
    lockfile.insert("gh:acme/retry@^1", resolved("1.4.0"));
    lockfile.save().unwrap();

    let mut loaded = Lockfile::load(folder.path()).unwrap();

    assert_eq!(loaded.get("gh:acme/retry@^1"), Some(&resolved("1.4.0")));
    assert_eq!(loaded.get("gh:acme/retry@^2"), None);
    assert!(loaded.remove("gh:acme/retry@^1"));
    assert!(!loaded.remove("gh:acme/retry@^1"));
    assert_eq!(loaded.packages().count(), 0);
}

#[test]
fn a_lockfile_with_errors_names_the_file_and_the_package() {
    let folder = tempfile::tempdir().unwrap();
    let path = folder.path().join("lucash.lock");
    for (text, message) in [
        ("version = [", "TOML parse error"),
        ("version = 2\n", "unknown lockfile version 2; update lucash"),
        (
            "[[package]]\nversion = \"1.0.0\"\n",
            "package 1: there is no text \"specifier\"",
        ),
        (
            "[[package]]\nspecifier = \"gh:acme/retry@^1\"\nversion = \"1.0.0\"\n",
            "package 1: there is no text \"tag\"",
        ),
    ] {
        fs::write(&path, text).unwrap();

        let error = Lockfile::load(folder.path()).unwrap_err();

        assert!(
            error.starts_with(&format!("{}: {message}", path.display())),
            "{error}"
        );
    }
}
