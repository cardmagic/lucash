use std::fs;

use crate::{
    cli::Dispatch,
    cli_tests::{run, run_in},
    resolve_tests::World,
    tree_tests::write_files,
};

fn manifest(world: &World) -> String {
    fs::read_to_string(world.project.path().join("lucash.toml")).unwrap()
}

#[test]
fn lv_add_records_the_dependency_and_locks_it() {
    let world = World::new();

    let result = run(&world, &["lv", "add", "gh:acme/retry@^1"]);

    assert_eq!(result.errors, "");
    assert_eq!(result.dispatch, Dispatch::Exit(0));
    assert_eq!(
        result.output,
        "added retry = \"gh:acme/retry@^1\" (1.2.0)\n"
    );
    assert_eq!(
        manifest(&world),
        "[dependencies]\nretry = \"gh:acme/retry@^1\"\n"
    );
    let lockfile = world.locked();
    assert_eq!(
        lockfile
            .get("gh:acme/retry@^1")
            .unwrap()
            .version
            .to_string(),
        "1.2.0"
    );
}

#[test]
fn lv_add_without_a_range_records_a_caret_range_of_the_newest_version() {
    let world = World::new();

    let result = run(&world, &["lv", "add", "gh:acme/retry"]);

    assert_eq!(
        result.output,
        "added retry = \"gh:acme/retry@^2.0.0\" (2.0.0)\n"
    );
    assert_eq!(
        manifest(&world),
        "[dependencies]\nretry = \"gh:acme/retry@^2.0.0\"\n"
    );
    let lockfile = world.locked();
    assert!(lockfile.get("gh:acme/retry@^2.0.0").is_some());
    assert!(lockfile.get("gh:acme/retry").is_none());
}

#[test]
fn lv_add_in_a_folder_of_a_project_changes_the_project() {
    let world = World::new();
    write_files(
        world.project.path(),
        &[
            ("lucash.toml", "[types]\nlevel = \"strict\"\n"),
            ("bin/x", ""),
        ],
    );

    let result = run_in(
        &world,
        &world.project.path().join("bin"),
        &["lv", "add", "gh:acme/retry@^1"],
    );

    assert_eq!(result.dispatch, Dispatch::Exit(0));
    assert_eq!(
        manifest(&world),
        "[types]\nlevel = \"strict\"\n\n[dependencies]\nretry = \"gh:acme/retry@^1\"\n"
    );
    assert!(world.project.path().join("lucash.lock").is_file());
}

#[test]
fn lv_add_of_a_file_of_a_package_is_an_error() {
    let world = World::new();

    let result = run(&world, &["lv", "add", "gh:acme/retry@^1/lib/x.lsh"]);

    assert_eq!(result.dispatch, Dispatch::Exit(1));
    assert_eq!(
        result.errors,
        "lv: lv add takes a package, not a file of a package\n"
    );
    assert!(!world.project.path().join("lucash.toml").exists());
}

#[test]
fn lv_add_of_a_package_that_does_not_resolve_writes_nothing() {
    let world = World::new();

    let result = run(&world, &["lv", "add", "gh:acme/nothing@^1"]);

    assert_eq!(result.dispatch, Dispatch::Exit(1));
    assert!(
        result.errors.starts_with("lv: cannot list the tags of "),
        "{}",
        result.errors
    );
    assert!(!world.project.path().join("lucash.toml").exists());
}

#[test]
fn a_command_with_the_wrong_number_of_words_prints_its_usage() {
    let world = World::new();

    for (words, usage) in [
        (&["lv", "add"][..], "lv add SPECIFIER"),
        (&["lv", "remove"][..], "lv remove NAME"),
        (&["lv", "lock", "x"][..], "lv lock"),
        (&["lv", "sync", "x"][..], "lv sync"),
        (&["lv", "vendor", "x"][..], "lv vendor"),
    ] {
        let result = run(&world, words);

        assert_eq!(result.dispatch, Dispatch::Exit(2));
        assert_eq!(result.errors, format!("lv: usage: {usage}\n"));
    }
}

#[test]
fn lv_remove_drops_the_dependency_and_its_lock_entry() {
    let world = World::new();
    run(&world, &["lv", "add", "gh:acme/retry@^1"]);

    let result = run(&world, &["lv", "remove", "retry"]);

    assert_eq!(result.dispatch, Dispatch::Exit(0));
    assert_eq!(result.output, "removed retry\n");
    assert_eq!(manifest(&world), "[dependencies]\n");
    assert!(world.locked().get("gh:acme/retry@^1").is_none());
}

#[test]
fn lv_remove_of_an_unknown_name_is_an_error() {
    let world = World::new();
    write_files(world.project.path(), &[("lucash.toml", "")]);

    let result = run(&world, &["lv", "remove", "retry"]);

    assert_eq!(result.dispatch, Dispatch::Exit(1));
    assert_eq!(
        result.errors,
        "lv: lucash.toml has no dependency named retry\n"
    );
}
