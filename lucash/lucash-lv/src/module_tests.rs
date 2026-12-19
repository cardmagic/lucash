use std::fs;

use crate::{
    resolve::lock_folder,
    resolve_tests::{RETRY, World},
    settings::Mode,
    tree_tests::write_files,
};

#[test]
fn the_module_of_a_package_is_main_in_its_manifest() {
    let world = World::new();
    world.mirror.publish(
        RETRY,
        "v1.5.0",
        &[
            ("lucash.toml", "[package]\nmain = \"lib/retry.lsh\"\n"),
            ("lib/retry.lsh", "main\n"),
            ("mod.lsh", "not main\n"),
        ],
    );

    assert_eq!(
        world.module(Mode::Online, None, "gh:acme/retry@^1"),
        Ok(String::from("main\n"))
    );
}

#[test]
fn a_specifier_with_a_file_loads_that_file_of_the_package() {
    let world = World::new();
    world.mirror.publish(
        RETRY,
        "v1.5.0",
        &[("mod.lsh", "mod\n"), ("lib/backoff.lsh", "backoff\n")],
    );

    assert_eq!(
        world.module(Mode::Online, None, "gh:acme/retry@^1/lib/backoff.lsh"),
        Ok(String::from("backoff\n"))
    );
}

#[test]
fn a_package_without_its_module_file_is_an_error() {
    let world = World::new();
    world
        .mirror
        .publish(RETRY, "v1.5.0", &[("README.md", "no module\n")]);

    assert_eq!(
        world.module(Mode::Online, None, "gh:acme/retry@^1"),
        Err(String::from(
            "github.com/acme/retry 1.5.0 has no file mod.lsh; set `main` in [package] of its lucash.toml"
        ))
    );
    assert_eq!(
        world.module(Mode::Online, None, "gh:acme/retry@^1/lib/x.lsh"),
        Err(String::from(
            "github.com/acme/retry 1.5.0 has no file lib/x.lsh"
        ))
    );
}

#[test]
fn a_bad_specifier_is_an_error() {
    let world = World::new();

    assert_eq!(
        world.module(Mode::Online, None, "gh:acme@1"),
        Err(String::from(
            "a package specifier is gh:owner/repo@range or git:host/path@range"
        ))
    );
}

#[test]
fn the_lock_folder_is_the_project_folder_outside_the_cache() {
    let world = World::new();
    let settings = world.settings(Mode::Online);
    write_files(
        world.project.path(),
        &[("lucash.toml", ""), ("bin/deploy.lsh", "")],
    );
    let project = fs::canonicalize(world.project.path()).unwrap();

    assert_eq!(
        lock_folder(&world.project.path().join("bin"), &settings),
        Some(project)
    );
    write_files(world.cache.path(), &[("packages/x/lucash.toml", "")]);
    assert_eq!(
        lock_folder(&world.cache.path().join("packages/x"), &settings),
        None
    );
    let outside = tempfile::tempdir().unwrap();
    assert_eq!(lock_folder(outside.path(), &settings), None);
}
