#[cfg(unix)]
use std::fs;
use std::path::Path;

#[cfg(unix)]
use crate::needs::find;
use crate::{
    needs::{Need, Search, version_in},
    version::Version,
};

fn version(text: &str) -> Option<String> {
    version_in(text).map(|found: Version| found.to_string())
}

/// Writes an executable `sh` script with a body into a folder.
#[cfg(unix)]
fn command(folder: &Path, name: &str, body: &str) {
    use std::os::unix::fs::PermissionsExt;
    let path = folder.join(name);
    fs::create_dir_all(folder).unwrap();
    fs::write(&path, format!("#!/bin/sh\n{body}\n")).unwrap();
    fs::set_permissions(&path, fs::Permissions::from_mode(0o755)).unwrap();
}

fn check(folder: &Path, name: &str, range: &str) -> Result<(), String> {
    let path = folder.display().to_string();
    Need { name, range }.check(&Search {
        path: &path,
        directory: folder,
    })
}

#[test]
fn the_version_is_the_first_number_with_two_or_three_parts() {
    assert_eq!(version("jq-1.7.1"), Some(String::from("1.7.1")));
    assert_eq!(
        version("git version 2.43.0\n"),
        Some(String::from("2.43.0"))
    );
    assert_eq!(
        version("GNU bash, version 5.2.21(1)-release (x86_64)"),
        Some(String::from("5.2.21"))
    );
    assert_eq!(version("Python 3.12"), Some(String::from("3.12.0")));
    assert_eq!(
        version("tool v10.0 uses lib 2.0.0"),
        Some(String::from("10.0.0"))
    );
    assert_eq!(version("addr 1.2.3.4"), Some(String::from("1.2.3")));
}

#[test]
fn text_without_a_number_with_a_dot_has_no_version() {
    assert_eq!(version("x86_64 build 7"), None);
    assert_eq!(version("tool 1. and .5"), None);
    assert_eq!(version(""), None);
}

#[cfg(unix)]
#[test]
fn find_takes_the_first_executable_file_on_the_path() {
    let root = tempfile::tempdir().unwrap();
    let (first, second) = (root.path().join("first"), root.path().join("second"));
    fs::create_dir_all(&first).unwrap();
    fs::write(first.join("deploy"), "not executable\n").unwrap();
    command(&second, "deploy", "exit 0");
    let path = format!("{}:{}", first.display(), second.display());

    let found = find(
        "deploy",
        &Search {
            path: &path,
            directory: root.path(),
        },
    );

    assert_eq!(found, Some(second.join("deploy")));
}

#[cfg(unix)]
#[test]
fn a_relative_or_empty_path_entry_starts_at_the_directory() {
    let root = tempfile::tempdir().unwrap();
    command(&root.path().join("bin"), "deploy", "exit 0");
    command(root.path(), "retry", "exit 0");
    let search = Search {
        path: "bin::/no/such/folder",
        directory: root.path(),
    };

    assert_eq!(
        find("deploy", &search),
        Some(root.path().join("bin").join("deploy"))
    );
    assert_eq!(find("retry", &search), Some(root.path().join("retry")));
    assert_eq!(find("missing", &search), None);
}

#[cfg(unix)]
#[test]
fn a_command_in_a_matching_version_meets_the_need() {
    let root = tempfile::tempdir().unwrap();
    command(root.path(), "jq", "echo jq-1.7.1");

    assert_eq!(check(root.path(), "jq", ">=1.7"), Ok(()));
}

#[cfg(unix)]
#[test]
fn a_command_in_another_version_breaks_the_need_with_an_install_hint() {
    let root = tempfile::tempdir().unwrap();
    command(root.path(), "jq", "echo jq-1.6");

    assert_eq!(
        check(root.path(), "jq", ">=1.7"),
        Err(String::from(
            "needs jq \">=1.7\": jq --version gives 1.6.0; install a matching version with a package manager, such as brew, apt, or mise"
        ))
    );
}

#[cfg(unix)]
#[test]
fn a_command_that_is_not_on_the_path_breaks_the_need() {
    let root = tempfile::tempdir().unwrap();

    assert_eq!(
        check(root.path(), "jq", ""),
        Err(String::from(
            "needs jq: jq is not on PATH; install it with a package manager, such as brew, apt, or mise"
        ))
    );
}

#[cfg(unix)]
#[test]
fn a_need_without_a_range_does_not_run_the_command() {
    let root = tempfile::tempdir().unwrap();
    let marker = root.path().join("ran");
    command(
        root.path(),
        "deploy",
        &format!("touch '{}'\nexit 1", marker.display()),
    );

    assert_eq!(check(root.path(), "deploy", ""), Ok(()));
    assert!(!marker.exists());
}

#[cfg(unix)]
#[test]
fn the_version_can_be_on_standard_error_and_the_status_can_be_1() {
    let root = tempfile::tempdir().unwrap();
    command(root.path(), "legacy", "echo 'legacy 2.4' >&2\nexit 1");

    assert_eq!(check(root.path(), "legacy", "^2.4"), Ok(()));
}

#[cfg(unix)]
#[test]
fn a_command_that_prints_no_version_breaks_a_need_with_a_range() {
    let root = tempfile::tempdir().unwrap();
    command(root.path(), "deploy", "echo 'unknown option'");

    assert_eq!(
        check(root.path(), "deploy", ">=1"),
        Err(String::from(
            "needs deploy \">=1\": deploy --version gives no version; remove the range to check only that deploy is on PATH"
        ))
    );
}

#[test]
fn a_range_that_is_not_valid_is_an_error() {
    let root = tempfile::tempdir().unwrap();

    assert_eq!(
        check(root.path(), "jq", "about 1.7"),
        Err(String::from(
            "needs jq \"about 1.7\": \"about 1.7\" is not a version range"
        ))
    );
}

#[test]
fn a_run_that_finds_its_file_busy_runs_again() {
    let mut calls = 0;
    let result = crate::needs::retry_busy(|| {
        calls += 1;
        if calls < 3 {
            return Err(std::io::Error::from(std::io::ErrorKind::ExecutableFileBusy));
        }
        Ok(calls)
    });

    assert_eq!(result.unwrap(), 3);
}

#[test]
fn a_run_stops_after_a_few_busy_tries_and_at_another_error() {
    let mut busy_calls = 0;
    let busy: std::io::Result<()> = crate::needs::retry_busy(|| {
        busy_calls += 1;
        Err(std::io::Error::from(std::io::ErrorKind::ExecutableFileBusy))
    });
    let mut other_calls = 0;
    let other: std::io::Result<()> = crate::needs::retry_busy(|| {
        other_calls += 1;
        Err(std::io::Error::from(std::io::ErrorKind::NotFound))
    });

    assert_eq!(
        busy.unwrap_err().kind(),
        std::io::ErrorKind::ExecutableFileBusy
    );
    assert_eq!(busy_calls, 6);
    assert_eq!(other.unwrap_err().kind(), std::io::ErrorKind::NotFound);
    assert_eq!(other_calls, 1);
}
