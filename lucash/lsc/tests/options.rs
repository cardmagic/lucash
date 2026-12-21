//! Command line options and positional filenames at the CLI boundary.

#[cfg(test)]
mod tests {
    use assert_cmd::Command;
    use std::fs;

    const UNTYPED: &str = "check() {\n  eval \"echo checked\"\n}\n";
    const STRICT: &str = "deploy:1:1: error: function `check` has no typed signature\n";
    const STRONG: &str = "deploy:1:1: error: function `check` has no typed signature\ndeploy:2:3: error: `eval` is not allowed in a strong file\n";

    fn lsc_in(directory: &tempfile::TempDir) -> Command {
        let mut command = Command::new(assert_cmd::cargo::cargo_bin!("lsc"));
        command
            .current_dir(directory.path())
            .env_remove("LUCASH_LEVEL");
        command
    }

    #[test]
    fn unknown_options_fail_before_any_file_is_checked() {
        let directory = tempfile::tempdir().unwrap();
        for flag in ["--bogus", "-q", "--strictly"] {
            fs::write(directory.path().join(flag), "echo hello\n").unwrap();
            for args in [vec![flag, "missing"], vec!["missing", flag]] {
                lsc_in(&directory)
                    .args(args)
                    .assert()
                    .code(2)
                    .stdout("")
                    .stderr(format!("lsc: unknown option \"{flag}\"\n"));
            }
        }
    }

    #[test]
    fn double_dash_terminates_options_including_help_and_version() {
        let directory = tempfile::tempdir().unwrap();
        for name in ["--help", "--version", "--unknown", "-q", "-", "--"] {
            fs::write(directory.path().join(name), "echo hello\n").unwrap();
            lsc_in(&directory)
                .args(["--", name])
                .assert()
                .code(0)
                .stdout("");
        }
        lsc_in(&directory).arg("-").assert().code(0).stdout("");
        lsc_in(&directory).arg("--").assert().code(2);
    }

    #[test]
    fn help_and_version_keep_their_left_to_right_early_return() {
        let directory = tempfile::tempdir().unwrap();
        for args in [["--help", "--bogus"], ["--version", "-q"]] {
            lsc_in(&directory).args(args).assert().code(0);
        }
        for args in [["--bogus", "--help"], ["-q", "--version"]] {
            lsc_in(&directory).args(args).assert().code(2).stdout("");
        }
    }

    #[test]
    fn aliases_set_the_level_floor_and_keep_the_highest_floor() {
        let directory = tempfile::tempdir().unwrap();
        fs::write(directory.path().join("deploy"), UNTYPED).unwrap();
        for args in [
            vec!["--strict", "deploy"],
            vec!["deploy", "--strict"],
            vec!["--strict", "--level", "off", "deploy"],
        ] {
            lsc_in(&directory)
                .args(args)
                .assert()
                .code(1)
                .stdout(STRICT);
        }
        for args in [
            vec!["--strong", "deploy"],
            vec!["--strong", "--strict", "deploy"],
            vec!["--strict", "--level", "strong", "deploy"],
            vec!["--strong", "--level", "basic", "deploy"],
        ] {
            lsc_in(&directory)
                .args(args)
                .assert()
                .code(1)
                .stdout(STRONG);
        }
        lsc_in(&directory)
            .env("LUCASH_LEVEL", "strong")
            .args(["--strict", "deploy"])
            .assert()
            .code(1)
            .stdout(STRONG);
        lsc_in(&directory)
            .env("LUCASH_LEVEL", "basic")
            .args(["--strong", "deploy"])
            .assert()
            .code(1)
            .stdout(STRONG);
    }

    #[test]
    fn audit_cannot_be_combined_with_either_level_alias() {
        let directory = tempfile::tempdir().unwrap();
        for alias in ["--strict", "--strong"] {
            for args in [["--audit", alias, "missing"], [alias, "--audit", "missing"]] {
                lsc_in(&directory).args(args).assert().code(2).stdout("")
                    .stderr("lsc: --audit cannot be combined with --level, --strict, --strong, or --verify\n");
            }
        }
    }
}
