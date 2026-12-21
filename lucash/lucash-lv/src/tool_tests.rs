use std::{fs, path::Path};

use crate::{
    cli::{Dispatch, LVX_USAGE},
    cli_tests::run,
    resolve_tests::World,
    tool::launcher_text,
    tree_tests::write_files,
};

const DEPLOY: &str = "github.com/acme/deploy";

/// A world with a deploy package that has one command.
fn with_tool() -> World {
    let world = World::new();
    world.mirror.publish(
        DEPLOY,
        "v1.0.0",
        &[
            ("lucash.toml", "[bin]\ndeploy = \"bin/deploy.lsh\"\n"),
            ("bin/deploy.lsh", "echo deploy\n"),
            ("bin/other.lsh", "echo other\n"),
        ],
    );
    world
}

fn bin(world: &World) -> std::path::PathBuf {
    world.project.path().join("bin")
}

#[test]
#[cfg(unix)]
fn lv_tool_install_writes_a_launcher_for_each_command() {
    let world = with_tool();

    let result = run(&world, &["lv", "tool", "install", "gh:acme/deploy@^1"]);

    assert_eq!(result.errors, "");
    assert_eq!(result.dispatch, Dispatch::Exit(0));
    assert_eq!(
        result.output,
        format!("installed deploy in {}\n", bin(&world).display())
    );
    let launcher = fs::read_to_string(bin(&world).join("deploy")).unwrap();
    assert!(
        launcher.starts_with(
            "#!/bin/sh\n# lv tool install wrote this file for gh:acme/deploy@^1\nexec '/opt/lucash/bin/lucash' '"
        ),
        "{launcher}"
    );
    assert!(
        launcher.ends_with("/bin/deploy.lsh' \"$@\"\n"),
        "{launcher}"
    );
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        let mode = fs::metadata(bin(&world).join("deploy"))
            .unwrap()
            .permissions()
            .mode();
        assert_eq!(mode & 0o777, 0o755);
    }
}

#[test]
fn a_launcher_for_a_binary_named_lv_uses_lv_run() {
    let text = launcher_text(
        Path::new("/opt/bin/lv"),
        Path::new("/cache/it's.lsh"),
        "gh:acme/deploy@^1",
    );

    assert_eq!(
        text,
        "#!/bin/sh\n# lv tool install wrote this file for gh:acme/deploy@^1\nexec '/opt/bin/lv' run '/cache/it'\\''s.lsh' \"$@\"\n"
    );
}

#[test]
fn lv_tool_install_takes_the_name_of_a_dependency() {
    let world = with_tool();
    write_files(
        world.project.path(),
        &[(
            "lucash.toml",
            "[dependencies]\ndeploy = \"gh:acme/deploy@^1\"\n",
        )],
    );

    let result = run(&world, &["lv", "tool", "install", "deploy"]);

    assert_eq!(result.dispatch, Dispatch::Exit(0));
    assert!(bin(&world).join("deploy").is_file());
}

#[test]
fn lv_tool_install_replaces_its_own_launcher_but_no_other_file() {
    let world = with_tool();
    run(&world, &["lv", "tool", "install", "gh:acme/deploy@^1"]);

    let again = run(&world, &["lv", "tool", "install", "gh:acme/deploy@^1"]);
    assert_eq!(again.dispatch, Dispatch::Exit(0));

    fs::write(bin(&world).join("deploy"), "#!/bin/sh\necho mine\n").unwrap();
    let result = run(&world, &["lv", "tool", "install", "gh:acme/deploy@^1"]);
    assert_eq!(result.dispatch, Dispatch::Exit(1));
    assert_eq!(
        result.errors,
        format!(
            "lv: {} exists, and lv did not write it\n",
            bin(&world).join("deploy").display()
        )
    );
}

#[test]
fn a_package_without_commands_is_an_error() {
    let world = World::new();

    let result = run(&world, &["lv", "tool", "install", "gh:acme/retry@^1"]);

    assert_eq!(result.dispatch, Dispatch::Exit(1));
    assert_eq!(
        result.errors,
        "lv: github.com/acme/retry 1.2.0 has no commands; a package names them in [bin] of its lucash.toml\n"
    );
}

#[test]
fn lv_tool_with_the_wrong_words_prints_its_usage() {
    let world = with_tool();

    for words in [
        &["lv", "tool"][..],
        &["lv", "tool", "install"],
        &["lv", "tool", "remove", "x"],
    ] {
        let result = run(&world, words);

        assert_eq!(result.dispatch, Dispatch::Exit(2));
        assert_eq!(result.errors, "lv: usage: lv tool install SPECIFIER|NAME\n");
    }
}

#[test]
fn lvx_runs_the_command_of_a_package_with_its_arguments() {
    let world = with_tool();

    let result = run(&world, &["lvx", "gh:acme/deploy@^1", "web1"]);

    let Dispatch::Shell(words) = result.dispatch else {
        unreachable!("{}", result.errors);
    };
    assert_eq!(words.first().map(String::as_str), Some("lucash"));
    assert!(
        Path::new(&words[1]).ends_with("bin/deploy.lsh"),
        "{words:?}"
    );
    assert_eq!(fs::read_to_string(&words[1]).unwrap(), "echo deploy\n");
    assert_eq!(words[2..], ["web1"]);
}

#[test]
fn lvx_takes_a_dependency_name_a_file_and_offline() {
    let world = with_tool();
    write_files(
        world.project.path(),
        &[(
            "lucash.toml",
            "[dependencies]\ndeploy = \"gh:acme/deploy@^1\"\n",
        )],
    );

    let by_name = run(&world, &["lvx", "deploy"]);
    let Dispatch::Shell(words) = by_name.dispatch else {
        unreachable!("{}", by_name.errors);
    };
    assert!(
        Path::new(&words[1]).ends_with("bin/deploy.lsh"),
        "{words:?}"
    );

    let by_file = run(
        &world,
        &["lvx", "--offline", "gh:acme/deploy@^1/bin/other.lsh"],
    );
    let Dispatch::Shell(file_words) = by_file.dispatch else {
        unreachable!("{}", by_file.errors);
    };
    assert_eq!(file_words[1], "--offline");
    assert!(
        Path::new(&file_words[2]).ends_with("bin/other.lsh"),
        "{file_words:?}"
    );
}

#[test]
fn lvx_errors_print_lvx_and_exit_with_status_1() {
    let world = with_tool();
    world.mirror.publish(
        DEPLOY,
        "v1.1.0",
        &[
            (
                "lucash.toml",
                "[bin]\nup = \"up.lsh\"\ndown = \"down.lsh\"\n",
            ),
            ("up.lsh", ""),
            ("down.lsh", ""),
        ],
    );

    let several = run(&world, &["lvx", "gh:acme/deploy@^1"]);
    assert_eq!(several.dispatch, Dispatch::Exit(1));
    assert_eq!(
        several.errors,
        "lvx: github.com/acme/deploy 1.1.0 has the commands down, up and none named deploy; name a file after the range\n"
    );

    let unknown = run(&world, &["lvx", "nothing"]);
    assert_eq!(unknown.dispatch, Dispatch::Exit(1));
    assert_eq!(
        unknown.errors,
        "lvx: \"nothing\" is not a package specifier, and no lucash.toml has a dependency named nothing\n"
    );
}

#[test]
fn lvx_without_a_package_prints_its_usage() {
    let world = with_tool();

    let result = run(&world, &["lvx"]);

    assert_eq!(result.dispatch, Dispatch::Exit(2));
    assert_eq!(result.errors, LVX_USAGE);
}

#[test]
fn binary_extensions_cannot_install_or_run_as_lvx_commands() {
    let world = World::new();
    world.mirror.publish(DEPLOY, "v1.0.0", &[
        ("lucash.toml", "[package]\nmain = 'mod.wasm'\n[extension]\nabi = 'lucash-v1'\nbackend = 'wasm'\npermissions = {}\n"),
        ("mod.wasm", "\0asm\x01\0\0\0"),
        ("mod.d.lsh", "export function add(x: number): number\n"),
    ]);
    for args in [
        &["lvx", "gh:acme/deploy@^1"][..],
        &["lvx", "gh:acme/deploy@^1/mod.wasm"][..],
        &["lv", "tool", "install", "gh:acme/deploy@^1"][..],
    ] {
        let result = run(&world, args);
        assert_eq!(result.dispatch, Dispatch::Exit(1));
        assert!(
            result
                .errors
                .contains("extensions cannot be installed or run")
        );
    }
    assert!(!bin(&world).exists());
}
