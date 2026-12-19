use std::{fs, path::Path};

use crate::{sha256, tree};

pub fn write_files(root: &Path, files: &[(&str, &str)]) {
    for (name, contents) in files {
        let path = root.join(name);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, contents).unwrap();
    }
}

#[test]
fn the_files_of_a_tree_are_its_regular_files_in_byte_order_without_git() {
    let root = tempfile::tempdir().unwrap();
    write_files(
        root.path(),
        &[
            ("mod.lsh", "export const port: number = 80\n"),
            ("lib/b.lsh", "b\n"),
            ("lib/a.lsh", "a\n"),
            ("Z.md", "z\n"),
            (".git/HEAD", "ref: refs/heads/main\n"),
            ("lib/.git/config", "x\n"),
        ],
    );
    #[cfg(unix)]
    std::os::unix::fs::symlink("/etc/hosts", root.path().join("hosts")).unwrap();

    assert_eq!(
        tree::files(root.path()).unwrap(),
        ["Z.md", "lib/a.lsh", "lib/b.lsh", "mod.lsh"]
    );
}

/// The shared vector: the checksum log computes the same hash from the
/// archive of the proxy.
#[test]
fn the_hash_of_the_shared_vector_tree_is_its_fixed_value() {
    let root = tempfile::tempdir().unwrap();
    write_files(
        root.path(),
        &[
            ("README.md", "# retry\n"),
            ("lib/backoff.lsh", "export const base: number = 2\n"),
            ("lib/zeta.lsh", "export const last: number = 26\n"),
            (
                "lib/caf\u{e9}.lsh",
                "export const accent: string = \"\u{e9}\"\n",
            ),
            (
                "mod.lsh",
                "export function retry(times: number) {\n  echo \"retry $times\"\n}\n",
            ),
            (".git/HEAD", "ref: refs/heads/main\n"),
        ],
    );
    #[cfg(unix)]
    std::os::unix::fs::symlink("mod.lsh", root.path().join("link.lsh")).unwrap();

    assert_eq!(
        tree::hash(root.path()).unwrap(),
        "sha256:19bfc73b7f4c3d897bfd36cd06df4906da22d3a5d99c865d97e458d1e4987371"
    );
}

#[test]
fn the_hash_of_a_tree_is_the_sha256_of_one_line_per_file() {
    let root = tempfile::tempdir().unwrap();
    write_files(root.path(), &[("mod.lsh", "one\n"), ("lib/x.lsh", "two\n")]);
    let list = format!(
        "{}  lib/x.lsh\n{}  mod.lsh\n",
        sha256::hex(b"two\n"),
        sha256::hex(b"one\n")
    );

    assert_eq!(
        tree::hash(root.path()).unwrap(),
        format!("sha256:{}", sha256::hex(list.as_bytes()))
    );
}

#[test]
fn the_hash_changes_when_a_file_changes_or_moves() {
    let first = tempfile::tempdir().unwrap();
    let second = tempfile::tempdir().unwrap();
    let third = tempfile::tempdir().unwrap();
    write_files(first.path(), &[("mod.lsh", "one\n")]);
    write_files(second.path(), &[("mod.lsh", "two\n")]);
    write_files(third.path(), &[("lib/mod.lsh", "one\n")]);

    let hashes = [first, second, third].map(|root| tree::hash(root.path()).unwrap());

    assert_ne!(hashes[0], hashes[1]);
    assert_ne!(hashes[0], hashes[2]);
}

#[test]
fn a_copy_of_a_tree_has_the_same_files_and_hash() {
    let from = tempfile::tempdir().unwrap();
    let to = tempfile::tempdir().unwrap();
    write_files(
        from.path(),
        &[
            ("mod.lsh", "one\n"),
            ("lib/x.lsh", "two\n"),
            (".git/HEAD", "x\n"),
        ],
    );

    tree::copy(from.path(), &to.path().join("copy")).unwrap();

    assert_eq!(
        tree::files(&to.path().join("copy")).unwrap(),
        ["lib/x.lsh", "mod.lsh"]
    );
    assert_eq!(
        tree::hash(&to.path().join("copy")).unwrap(),
        tree::hash(from.path()).unwrap()
    );
}

#[test]
fn a_tree_that_does_not_exist_is_an_error() {
    let root = tempfile::tempdir().unwrap();
    let missing = root.path().join("missing");

    let error = tree::files(&missing).unwrap_err();

    assert!(
        error.starts_with(&format!("cannot read {}: ", missing.display())),
        "{error}"
    );
}
