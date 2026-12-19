use std::{collections::HashMap, path::PathBuf};

use crate::settings::{Mode, Settings};

fn settings(pairs: &[(&str, &str)]) -> Result<Settings, String> {
    let variables: HashMap<String, String> = pairs
        .iter()
        .map(|(name, value)| ((*name).to_owned(), (*value).to_owned()))
        .collect();
    Settings::from_variables(|name| variables.get(name).cloned())
}

#[test]
fn lucash_cache_names_the_cache_folder() {
    let found = settings(&[
        ("LUCASH_CACHE", "/data/lucash"),
        ("XDG_CACHE_HOME", "/xdg"),
        ("HOME", "/home/user"),
    ])
    .unwrap();

    assert_eq!(found.cache, PathBuf::from("/data/lucash"));
}

#[test]
fn without_lucash_cache_the_cache_is_in_xdg_cache_home() {
    let found = settings(&[("XDG_CACHE_HOME", "/xdg"), ("HOME", "/home/user")]).unwrap();

    assert_eq!(found.cache, PathBuf::from("/xdg/lucash"));
}

#[test]
fn without_xdg_cache_home_the_cache_is_in_the_home_folder() {
    let found = settings(&[("XDG_CACHE_HOME", ""), ("HOME", "/home/user")]).unwrap();

    assert_eq!(found.cache, PathBuf::from("/home/user/.cache/lucash"));
}

#[test]
fn without_a_home_folder_the_cache_is_an_error() {
    assert_eq!(
        settings(&[]).err(),
        Some(String::from(
            "cannot find the package cache; set LUCASH_CACHE or HOME"
        ))
    );
}

#[test]
fn lucash_offline_turns_off_the_network() {
    let home = ("HOME", "/home/user");

    assert_eq!(settings(&[home]).unwrap().mode, Mode::Online);
    assert_eq!(
        settings(&[home, ("LUCASH_OFFLINE", "1")]).unwrap().mode,
        Mode::Offline
    );
    assert_eq!(
        settings(&[home, ("LUCASH_OFFLINE", "0")]).unwrap().mode,
        Mode::Online
    );
    assert_eq!(
        settings(&[home, ("LUCASH_OFFLINE", "")]).unwrap().mode,
        Mode::Online
    );
}

#[test]
fn read_only_settings_never_use_the_network_or_write() {
    let found = settings(&[("HOME", "/home/user")]).unwrap().read_only();

    assert_eq!(found.mode, Mode::ReadOnly);
}

#[test]
fn lucash_git_mirror_gives_the_base_of_a_git_mirror() {
    let home = ("HOME", "/home/user");

    assert_eq!(settings(&[home]).unwrap().git_mirror, None);
    assert_eq!(
        settings(&[home, ("LUCASH_PROXY", "/srv/mirror")])
            .unwrap()
            .git_mirror,
        None
    );
    assert_eq!(
        settings(&[home, ("LUCASH_GIT_MIRROR", "/srv/mirror")])
            .unwrap()
            .git_mirror,
        Some(String::from("/srv/mirror"))
    );
}

#[test]
fn lucash_bin_names_the_folder_for_commands_or_the_default_is_local_bin() {
    let home = ("HOME", "/home/user");

    assert_eq!(
        settings(&[home]).unwrap().bin,
        Some(PathBuf::from("/home/user/.local/bin"))
    );
    assert_eq!(
        settings(&[home, ("LUCASH_BIN", "/opt/tools")]).unwrap().bin,
        Some(PathBuf::from("/opt/tools"))
    );
    assert_eq!(settings(&[("LUCASH_CACHE", "/cache")]).unwrap().bin, None);
}

#[test]
fn gh_packages_use_the_module_proxy_unless_lucash_proxy_is_direct() {
    let home = ("HOME", "/home/user");

    assert_eq!(
        settings(&[home]).unwrap().proxy,
        Some(String::from("https://proxy.lucash.org"))
    );
    assert_eq!(
        settings(&[home, ("LUCASH_PROXY", "direct")]).unwrap().proxy,
        None
    );
    assert_eq!(
        settings(&[home, ("LUCASH_PROXY", "http://127.0.0.1:8080")])
            .unwrap()
            .proxy,
        Some(String::from("http://127.0.0.1:8080"))
    );
}

#[test]
fn lucash_private_lists_globs_of_sources_that_never_use_the_proxy() {
    let found = settings(&[
        ("HOME", "/home/user"),
        (
            "LUCASH_PRIVATE",
            "github.com/acme/*, *.example.com/team,github.com/tools/re*y",
        ),
    ])
    .unwrap();

    for source in [
        "github.com/acme/retry",
        "github.com/Acme/Retry",
        "git.example.com/team/log",
        "github.com/tools/retry",
        "github.com/tools/ready",
    ] {
        assert!(found.is_private(source), "{source}");
    }
    for source in [
        "github.com/other/retry",
        "github.com/acme",
        "example.com/team/log",
        "github.com/tools/retrying",
    ] {
        assert!(!found.is_private(source), "{source}");
    }
    assert!(
        !settings(&[("HOME", "/home/user")])
            .unwrap()
            .is_private("github.com/acme/retry")
    );
}

#[test]
fn the_checksum_log_is_on_unless_lucash_sumdb_is_off() {
    let home = ("HOME", "/home/user");

    assert_eq!(
        settings(&[home]).unwrap().sumdb,
        Some(String::from("https://sum.lucash.org"))
    );
    assert_eq!(
        settings(&[home, ("LUCASH_SUMDB", "off")]).unwrap().sumdb,
        None
    );
    assert_eq!(
        settings(&[home, ("LUCASH_SUMDB", "http://127.0.0.1:8081")])
            .unwrap()
            .sumdb,
        Some(String::from("http://127.0.0.1:8081"))
    );
}

#[test]
fn the_key_of_the_log_is_compiled_in_unless_lucash_sumdb_key_sets_one() {
    let home = ("HOME", "/home/user");

    assert_eq!(
        settings(&[home]).unwrap().sumdb_key,
        "Zq+Xf6vphvOf8V7N7gd/xo2mt91NgTJ2d4ARq5qSCfg="
    );
    assert_eq!(
        settings(&[home, ("LUCASH_SUMDB_KEY", "AAAA")])
            .unwrap()
            .sumdb_key,
        "AAAA"
    );
}
