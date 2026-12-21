use std::{fs, path::Path};

use crate::{
    manifest::{Manifest, project, remove_dependency, set_dependency},
    tree_tests::write_files,
};

fn manifest_text(folder: &Path) -> String {
    fs::read_to_string(folder.join("lucash.toml")).unwrap()
}

#[test]
fn a_manifest_gives_the_main_file_the_commands_and_the_dependencies() {
    let folder = tempfile::tempdir().unwrap();
    write_files(
        folder.path(),
        &[(
            "lucash.toml",
            "[package]\nname = \"retry\"\nmain = \"lib/retry.lsh\"\n\n\
             [bin]\nretry = \"bin/retry.lsh\"\n\n\
             [dependencies]\nlog = \"gh:acme/log@^2\"\n",
        )],
    );

    let manifest = Manifest::read(folder.path()).unwrap();

    assert_eq!(manifest.main.as_deref(), Some("lib/retry.lsh"));
    assert_eq!(
        manifest.bin.get("retry").map(String::as_str),
        Some("bin/retry.lsh")
    );
    assert_eq!(
        manifest.dependencies.get("log").map(String::as_str),
        Some("gh:acme/log@^2")
    );
}

#[test]
fn a_folder_without_a_manifest_has_an_empty_one() {
    let folder = tempfile::tempdir().unwrap();

    let manifest = Manifest::read(folder.path()).unwrap();

    assert_eq!(manifest, Manifest::default());
}

#[test]
fn a_manifest_path_outside_the_package_is_an_error() {
    let folder = tempfile::tempdir().unwrap();
    let path = folder.path().join("lucash.toml");
    for (text, message) in [
        (
            "[package]\nmain = \"../x.lsh\"\n",
            "`main` must be a path in the package",
        ),
        (
            "[bin]\nx = \"/bin/sh\"\n",
            "`x` in [bin] must be a path in the package",
        ),
        (
            "[dependencies]\nx = 1\n",
            "`x` in [dependencies] must be text",
        ),
        (
            "[bin]\n\"../x\" = \"x.lsh\"\n",
            "`../x` in [bin] must be a plain command name",
        ),
        ("[package\n", "TOML parse error"),
    ] {
        fs::write(&path, text).unwrap();

        let error = Manifest::read(folder.path()).unwrap_err();

        assert!(
            error.starts_with(&format!("{}: {message}", path.display())),
            "{error}"
        );
    }
}

#[test]
fn the_project_is_the_nearest_folder_with_a_manifest() {
    let folder = tempfile::tempdir().unwrap();
    write_files(
        folder.path(),
        &[
            ("lucash.toml", ""),
            ("tools/lucash.toml", ""),
            ("tools/bin/x", ""),
        ],
    );

    assert_eq!(
        project(&folder.path().join("tools/bin")),
        Some(folder.path().join("tools"))
    );
    assert_eq!(
        project(&folder.path().join("other")),
        Some(folder.path().to_path_buf())
    );
}

#[test]
fn a_dependency_goes_into_a_new_manifest() {
    let folder = tempfile::tempdir().unwrap();

    set_dependency(folder.path(), "retry", "gh:acme/retry@^1").unwrap();

    assert_eq!(
        manifest_text(folder.path()),
        "[dependencies]\nretry = \"gh:acme/retry@^1\"\n"
    );
}

#[test]
fn a_dependency_goes_at_the_end_of_the_table_and_keeps_the_other_lines() {
    let folder = tempfile::tempdir().unwrap();
    write_files(
        folder.path(),
        &[(
            "lucash.toml",
            "# The deploy tools\n[types]\nlevel = \"strict\"\n\n\
             [dependencies]\nlog = \"gh:acme/log@^2\" # logs\n\n[bin]\nx = \"x.lsh\"\n",
        )],
    );

    set_dependency(folder.path(), "retry", "gh:acme/retry@^1").unwrap();

    assert_eq!(
        manifest_text(folder.path()),
        "# The deploy tools\n[types]\nlevel = \"strict\"\n\n\
         [dependencies]\nlog = \"gh:acme/log@^2\" # logs\nretry = \"gh:acme/retry@^1\"\n\n\
         [bin]\nx = \"x.lsh\"\n"
    );
}

#[test]
fn a_dependency_with_the_same_name_changes_in_place() {
    let folder = tempfile::tempdir().unwrap();
    write_files(
        folder.path(),
        &[(
            "lucash.toml",
            "[dependencies]\nretry = \"gh:acme/retry@^1\"\nlog = \"gh:acme/log@^2\"\n",
        )],
    );

    set_dependency(folder.path(), "retry", "gh:acme/retry@^2").unwrap();

    assert_eq!(
        manifest_text(folder.path()),
        "[dependencies]\nretry = \"gh:acme/retry@^2\"\nlog = \"gh:acme/log@^2\"\n"
    );
}

#[test]
fn a_manifest_without_the_table_gets_it_at_the_end() {
    let folder = tempfile::tempdir().unwrap();
    write_files(
        folder.path(),
        &[("lucash.toml", "[types]\nlevel = \"strict\"")],
    );

    set_dependency(folder.path(), "acme.retry", "gh:acme/acme.retry@^1").unwrap();

    assert_eq!(
        manifest_text(folder.path()),
        "[types]\nlevel = \"strict\"\n\n[dependencies]\n\"acme.retry\" = \"gh:acme/acme.retry@^1\"\n"
    );
}

#[test]
fn a_removed_dependency_loses_its_line() {
    let folder = tempfile::tempdir().unwrap();
    write_files(
        folder.path(),
        &[(
            "lucash.toml",
            "[dependencies]\nretry = \"gh:acme/retry@^1\"\nlog = \"gh:acme/log@^2\"\n",
        )],
    );

    assert_eq!(remove_dependency(folder.path(), "retry"), Ok(true));
    assert_eq!(remove_dependency(folder.path(), "retry"), Ok(false));
    assert_eq!(
        manifest_text(folder.path()),
        "[dependencies]\nlog = \"gh:acme/log@^2\"\n"
    );
}

#[test]
fn wasm_extensions_require_the_exact_closed_manifest_contract() {
    let folder = tempfile::tempdir().unwrap();
    let path = folder.path().join("lucash.toml");
    let valid = "[package]\nmain = 'mod.wasm'\n[extension]\nabi = 'lucash-v1'\nbackend = 'wasm'\npermissions = {}\n";
    fs::write(&path, valid).unwrap();
    assert!(Manifest::read(folder.path()).unwrap().extension);
    for invalid in [
        valid.replace("permissions = {}", "permissions = []"),
        valid.replace("permissions = {}", "permissions = { filesystem = false }"),
        valid.replace("permissions = {}\n", ""),
        valid.replace("lucash-v1", "lucash-v2"),
        valid.replace("backend = 'wasm'", "backend = 'native'"),
        valid.replace("mod.wasm", "../mod.wasm"),
        valid.replace("mod.wasm", "other.wasm"),
        format!("{valid}unknown = true\n"),
        format!("{valid}[bin]\nrun = 'mod.wasm'\n"),
        "[package]\nmain = 'mod.wasm'\n".to_owned(),
    ] {
        fs::write(&path, invalid).unwrap();
        assert!(Manifest::read(folder.path()).is_err());
    }
}
