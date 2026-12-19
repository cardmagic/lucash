use std::{collections::HashMap, path::Path};

use crate::{
    cli::{Context, Dispatch, LVX_USAGE, USAGE, dispatch},
    resolve_tests::World,
};

/// Runs the binary logic with the settings of a world.
pub struct Run {
    pub dispatch: Dispatch,
    pub output: String,
    pub errors: String,
}

pub fn run_in(world: &World, directory: &Path, arguments: &[&str]) -> Run {
    run_with(world, directory, &[], arguments)
}

/// Runs the binary logic with the settings of a world, and other values
/// of some variables.
pub fn run_with(
    world: &World,
    directory: &Path,
    changes: &[(&str, &str)],
    arguments: &[&str],
) -> Run {
    let mut variables = HashMap::from([
        (
            String::from("LUCASH_CACHE"),
            world.cache.path().display().to_string(),
        ),
        (String::from("LUCASH_GIT_MIRROR"), world.mirror.base()),
        (String::from("LUCASH_PROXY"), String::from("direct")),
        (String::from("LUCASH_SUMDB"), String::from("off")),
        (
            String::from("LUCASH_BIN"),
            world.project.path().join("bin").display().to_string(),
        ),
    ]);
    for (name, value) in changes {
        variables.insert((*name).to_owned(), (*value).to_owned());
    }
    let variable = |name: &str| variables.get(name).cloned();
    let context = Context {
        directory,
        executable: Path::new("/opt/lucash/bin/lucash"),
        variable: &variable,
    };
    let arguments: Vec<String> = arguments.iter().map(|word| (*word).to_owned()).collect();
    let mut output = Vec::new();
    let mut errors = Vec::new();
    let dispatch = dispatch(&arguments, &context, &mut output, &mut errors);
    Run {
        dispatch,
        output: String::from_utf8(output).unwrap(),
        errors: String::from_utf8(errors).unwrap(),
    }
}

pub fn run(world: &World, arguments: &[&str]) -> Run {
    run_in(world, world.project.path(), arguments)
}

fn shell(words: &[&str]) -> Dispatch {
    Dispatch::Shell(words.iter().map(|word| (*word).to_owned()).collect())
}

#[test]
fn the_lucash_name_runs_the_shell_with_the_same_words() {
    let world = World::new();

    assert_eq!(
        run(&world, &["lucash", "add"]).dispatch,
        shell(&["lucash", "add"])
    );
    assert_eq!(run(&world, &["-lucash"]).dispatch, shell(&["-lucash"]));
}

#[test]
fn lv_run_is_the_shell_with_the_script_and_its_arguments() {
    let world = World::new();

    assert_eq!(
        run(&world, &["/usr/local/bin/lv", "run", "deploy.lsh", "web1"]).dispatch,
        shell(&["lucash", "deploy.lsh", "web1"])
    );
    assert_eq!(
        run(&world, &["lv", "--offline", "run", "deploy.lsh"]).dispatch,
        shell(&["lucash", "--offline", "deploy.lsh"])
    );
}

#[test]
fn lv_without_a_command_prints_the_usage_and_exits_with_status_2() {
    let world = World::new();

    let result = run(&world, &["lv"]);

    assert_eq!(result.dispatch, Dispatch::Exit(2));
    assert_eq!(result.errors, USAGE);
}

#[test]
fn lv_help_prints_the_usage() {
    let world = World::new();

    for help in ["help", "--help", "-h"] {
        let result = run(&world, &["lv", help]);

        assert_eq!(result.dispatch, Dispatch::Exit(0));
        assert_eq!(result.output, USAGE);
    }
}

#[test]
fn lvx_help_prints_the_usage() {
    let world = World::new();

    for help in ["--help", "-h"] {
        let result = run(&world, &["lvx", help]);

        assert_eq!(result.dispatch, Dispatch::Exit(0));
        assert_eq!(result.output, LVX_USAGE);
        assert_eq!(result.errors, "");
    }
}

#[test]
fn lvx_help_word_still_resolves_as_a_package_name() {
    let world = World::new();

    let result = run(&world, &["lvx", "help"]);

    assert_eq!(result.dispatch, Dispatch::Exit(1));
    assert_eq!(result.output, "");
    assert_eq!(
        result.errors,
        "lvx: \"help\" is not a package specifier, and no lucash.toml has a dependency named help\n"
    );
}

#[test]
fn lvx_offline_help_prints_the_usage() {
    let world = World::new();

    let result = run(&world, &["lvx", "--offline", "--help"]);

    assert_eq!(result.dispatch, Dispatch::Exit(0));
    assert_eq!(result.output, LVX_USAGE);
    assert_eq!(result.errors, "");
}

#[test]
fn lvx_without_a_package_prints_the_usage_and_exits_with_status_2() {
    let world = World::new();

    let result = run(&world, &["lvx"]);

    assert_eq!(result.dispatch, Dispatch::Exit(2));
    assert_eq!(result.output, "");
    assert_eq!(result.errors, LVX_USAGE);
}

#[test]
fn an_unknown_command_is_an_error() {
    let world = World::new();

    let result = run(&world, &["lv", "publish"]);

    assert_eq!(result.dispatch, Dispatch::Exit(2));
    assert_eq!(
        result.errors,
        format!("lv: unknown command `publish`\n{USAGE}")
    );
}

#[test]
fn lv_lucash_install_is_not_built_yet() {
    let world = World::new();

    let result = run(&world, &["lv", "lucash", "install", "0.3.0"]);

    assert_eq!(result.dispatch, Dispatch::Exit(2));
    assert_eq!(
        result.errors,
        "lv: `lv lucash install` comes in phase 3 (spec section 10.6), and it is not built yet\n"
    );
}
