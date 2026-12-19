use std::fs;

use crate::{
    cli::Dispatch,
    cli_tests::{run, run_in},
    resolve_tests::{RETRY, World},
    settings::Mode,
    tree_tests::write_files,
};

const DEPLOY: &str = "github.com/acme/deploy";
const LOG: &str = "github.com/acme/log";

/// A world where deploy depends on log, and the project depends on deploy
/// and retry.
fn with_dependencies() -> World {
    let world = World::new();
    world.mirror.publish(LOG, "v2.1.0", &[("mod.lsh", "log\n")]);
    world.mirror.publish(
        DEPLOY,
        "v1.0.0",
        &[
            ("mod.lsh", "deploy\n"),
            ("lucash.toml", "[dependencies]\nlog = \"gh:acme/log@^2\"\n"),
        ],
    );
    write_files(
        world.project.path(),
        &[(
            "lucash.toml",
            "[dependencies]\ndeploy = \"gh:acme/deploy@^1\"\nretry = \"gh:acme/retry@^1\"\n",
        )],
    );
    world
}

#[test]
fn lv_lock_locks_each_dependency_and_the_dependencies_of_its_packages() {
    let world = with_dependencies();

    let result = run(&world, &["lv", "lock"]);

    assert_eq!(result.errors, "");
    assert_eq!(result.dispatch, Dispatch::Exit(0));
    assert_eq!(
        result.output,
        "gh:acme/deploy@^1 = 1.0.0\ngh:acme/log@^2 = 2.1.0\ngh:acme/retry@^1 = 1.2.0\n"
    );
    let lockfile = world.locked();
    assert_eq!(lockfile.packages().count(), 3);
}

#[test]
fn lv_lock_keeps_a_locked_version() {
    let world = with_dependencies();
    run(&world, &["lv", "lock"]);
    world
        .mirror
        .publish(RETRY, "v1.3.0", &[("mod.lsh", "three\n")]);

    let result = run(&world, &["lv", "lock"]);

    assert!(
        result.output.contains("gh:acme/retry@^1 = 1.2.0\n"),
        "{}",
        result.output
    );
}

#[test]
fn lv_lock_outside_a_project_is_an_error() {
    let world = World::new();
    let outside = tempfile::tempdir().unwrap();

    let result = run_in(&world, outside.path(), &["lv", "lock"]);

    assert_eq!(result.dispatch, Dispatch::Exit(1));
    assert_eq!(
        result.errors,
        format!(
            "lv: there is no lucash.toml in {} or a parent folder\n",
            outside.path().display()
        )
    );
}

#[test]
fn lv_sync_fetches_each_locked_package_into_an_empty_cache() {
    let world = with_dependencies();
    run(&world, &["lv", "lock"]);
    world
        .module(
            Mode::Online,
            Some(world.project.path()),
            "gh:acme/retry@~1.0",
        )
        .unwrap();
    world.empty_cache();

    let result = run(&world, &["lv", "sync"]);

    assert_eq!(result.errors, "");
    assert_eq!(result.output, "synced 4 packages\n");
    let lock = Some(world.project.path());
    assert_eq!(
        world.module(Mode::Offline, lock, "gh:acme/retry@^1"),
        Ok(String::from("two\n"))
    );
    assert_eq!(
        world.module(Mode::Offline, lock, "gh:acme/retry@~1.0"),
        Ok(String::from("one\n"))
    );
    assert_eq!(
        world.module(Mode::Offline, lock, "gh:acme/log@^2"),
        Ok(String::from("log\n"))
    );
}

#[test]
fn lv_sync_stops_at_a_tag_that_moved() {
    let world = with_dependencies();
    run(&world, &["lv", "lock"]);
    world.empty_cache();
    world
        .mirror
        .publish(RETRY, "v1.2.0", &[("mod.lsh", "changed\n")]);

    let result = run(&world, &["lv", "sync"]);

    assert_eq!(result.dispatch, Dispatch::Exit(1));
    assert!(
        result
            .errors
            .starts_with("lv: \"gh:acme/retry@^1\": tag v1.2.0 of github.com/acme/retry has hash "),
        "{}",
        result.errors
    );
}

#[test]
fn lv_sync_offline_with_an_empty_cache_is_an_error() {
    let world = with_dependencies();
    run(&world, &["lv", "lock"]);
    world.empty_cache();

    let result = run(&world, &["lv", "--offline", "sync"]);

    assert_eq!(result.dispatch, Dispatch::Exit(1));
    assert_eq!(
        result.errors,
        "lv: \"gh:acme/deploy@^1\": the package is not in the cache, and lucash is offline; run `lv sync` while online\n"
    );
}

#[test]
fn lv_vendor_copies_each_locked_package_into_lucash_modules() {
    let world = with_dependencies();
    write_files(
        world.project.path(),
        &[(
            "lucash_modules/github.com/acme/retry@1.2.0/old.lsh",
            "old\n",
        )],
    );

    let result = run(&world, &["lv", "vendor"]);

    assert_eq!(result.errors, "");
    assert_eq!(result.output, "vendored 3 packages into lucash_modules\n");
    let vendored = world.project.path().join("lucash_modules/github.com/acme");
    assert_eq!(
        fs::read_to_string(vendored.join("retry@1.2.0/mod.lsh")).unwrap(),
        "two\n"
    );
    assert!(!vendored.join("retry@1.2.0/old.lsh").exists());
    assert_eq!(
        fs::read_to_string(vendored.join("log@2.1.0/mod.lsh")).unwrap(),
        "log\n"
    );
}
