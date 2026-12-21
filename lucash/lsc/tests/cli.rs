//! Runs the `lsc` binary on scripts in a temporary directory.

#[cfg(test)]
mod cli {
    use std::fs;

    use assert_cmd::Command;

    fn lsc_in(directory: &tempfile::TempDir) -> Command {
        let mut command = Command::new(assert_cmd::cargo::cargo_bin!("lsc"));
        command.current_dir(directory.path());
        command.env_remove("LUCASH_LEVEL");
        command
    }

    #[test]
    fn lsc_prints_each_type_error_and_exits_with_status_1() {
        let directory = tempfile::tempdir().unwrap();
        let script =
            "function wait_for(seconds: number) {\n  sleep \"$seconds\"\n}\nwait_for soon\n";
        fs::write(directory.path().join("wait"), script).unwrap();

        lsc_in(&directory).arg("wait").assert().code(1).stdout(
            "wait:4:10: error: argument 1 of `wait_for` must be a number, but \"soon\" is not a number\n",
        );
    }

    #[test]
    fn lsc_prints_nothing_and_exits_with_status_0_for_a_script_without_type_errors() {
        let directory = tempfile::tempdir().unwrap();
        fs::write(directory.path().join("plain"), "echo hello\n").unwrap();

        lsc_in(&directory).arg("plain").assert().code(0).stdout("");
    }

    #[test]
    fn lsc_reports_a_file_that_it_cannot_read_and_exits_with_status_1() {
        let directory = tempfile::tempdir().unwrap();

        let output = lsc_in(&directory).arg("missing").output().unwrap();

        assert_eq!(output.status.code(), Some(1));
        let errors = String::from_utf8_lossy(&output.stderr);
        assert!(errors.starts_with("lsc: cannot read missing: "), "{errors}");
    }

    #[test]
    fn lsc_without_a_file_prints_its_usage_and_exits_with_status_2() {
        let directory = tempfile::tempdir().unwrap();

        lsc_in(&directory)
            .assert()
            .code(2)
            .stderr("usage: lsc [--verify] [--level LEVEL] FILE...\n");
    }

    const UNTYPED: &str = "check() {\n  eval \"echo checked\"\n}\n";

    fn untyped_in(directory: &tempfile::TempDir) {
        fs::write(directory.path().join("deploy"), UNTYPED).unwrap();
    }

    #[test]
    fn lsc_level_sets_the_lowest_level_of_each_file() {
        let directory = tempfile::tempdir().unwrap();
        untyped_in(&directory);

        lsc_in(&directory)
            .args(["--level", "strict", "deploy"])
            .assert()
            .code(1)
            .stdout("deploy:1:1: error: function `check` has no typed signature\n");
    }

    #[test]
    fn lucash_level_in_the_environment_sets_the_lowest_level() {
        let directory = tempfile::tempdir().unwrap();
        untyped_in(&directory);

        lsc_in(&directory)
            .env("LUCASH_LEVEL", "strict")
            .arg("deploy")
            .assert()
            .code(1)
            .stdout("deploy:1:1: error: function `check` has no typed signature\n");
    }

    #[test]
    fn the_highest_of_the_command_line_and_the_environment_applies() {
        let directory = tempfile::tempdir().unwrap();
        untyped_in(&directory);

        lsc_in(&directory)
            .env("LUCASH_LEVEL", "strong")
            .args(["--level", "strict", "deploy"])
            .assert()
            .code(1)
            .stdout(
                "deploy:1:1: error: function `check` has no typed signature\ndeploy:2:3: error: `eval` is not allowed in a strong file\n",
            );
    }

    #[test]
    fn an_empty_lucash_level_sets_no_level() {
        let directory = tempfile::tempdir().unwrap();
        untyped_in(&directory);

        lsc_in(&directory)
            .env("LUCASH_LEVEL", "")
            .arg("deploy")
            .assert()
            .code(0)
            .stdout("");
    }

    #[test]
    fn an_unknown_level_is_an_error_with_status_2() {
        let directory = tempfile::tempdir().unwrap();
        untyped_in(&directory);

        lsc_in(&directory)
            .args(["--level", "loud", "deploy"])
            .assert()
            .code(2)
            .stderr(
                "lsc: --level has an unknown level \"loud\"; use off, basic, strict, or strong\n",
            );
        lsc_in(&directory)
            .env("LUCASH_LEVEL", "loud")
            .arg("deploy")
            .assert()
            .code(2)
            .stderr("lsc: LUCASH_LEVEL has an unknown level \"loud\"; use off, basic, strict, or strong\n");
    }

    #[test]
    fn lsc_level_without_a_value_prints_its_usage() {
        let directory = tempfile::tempdir().unwrap();

        lsc_in(&directory)
            .arg("--level")
            .assert()
            .code(2)
            .stderr("usage: lsc [--verify] [--level LEVEL] FILE...\n");
    }

    const USAGE: &str = "usage: lsc [--verify] [--level LEVEL] FILE...\n";

    #[test]
    fn lsc_help_prints_the_usage_and_exits_with_status_0() {
        let directory = tempfile::tempdir().unwrap();

        for word in ["--help", "-h"] {
            lsc_in(&directory).arg(word).assert().code(0).stdout(USAGE);
        }
    }

    #[test]
    fn lsc_help_works_without_a_file_and_with_a_level() {
        let directory = tempfile::tempdir().unwrap();

        for arguments in [
            vec!["--level", "strict", "--help"],
            vec!["--help", "--level"],
            vec!["--level", "strict", "-h"],
        ] {
            lsc_in(&directory)
                .args(arguments)
                .assert()
                .code(0)
                .stdout(USAGE);
        }
    }

    #[test]
    fn lsc_version_prints_its_version_and_exits_with_status_0() {
        let directory = tempfile::tempdir().unwrap();
        let version = format!("lsc {}\n", env!("CARGO_PKG_VERSION"));

        for word in ["--version", "-V"] {
            lsc_in(&directory)
                .arg(word)
                .assert()
                .code(0)
                .stdout(version.clone());
        }
    }

    #[test]
    fn lsc_version_works_without_a_file_and_with_a_level() {
        let directory = tempfile::tempdir().unwrap();
        let version = format!("lsc {}\n", env!("CARGO_PKG_VERSION"));

        lsc_in(&directory)
            .args(["--level", "strict", "--version"])
            .assert()
            .code(0)
            .stdout(version);
    }

    #[test]
    fn lsc_checks_a_file_named_like_help_through_a_folder_path() {
        let directory = tempfile::tempdir().unwrap();
        fs::write(directory.path().join("--help"), "echo hello\n").unwrap();

        lsc_in(&directory)
            .arg("./--help")
            .assert()
            .code(0)
            .stdout("");
    }
}

#[cfg(test)]
mod proof {
    use std::{fs, process::Command};

    fn check(source: &str) -> (Option<i32>, String) {
        let directory = tempfile::tempdir().unwrap();
        let module = "export function positive(value: number): boolean\n  requires value > 0\n";
        fs::write(directory.path().join("lib.d.lsh"), module).unwrap();
        fs::write(
            directory.path().join("lib.lsh"),
            format!("# typed: strong\n{module}{{\n return 0\n}}\nexport function any_number(value: number): boolean {{ return 0; }}\n"),
        )
        .unwrap();
        fs::write(directory.path().join("main.lsh"), source).unwrap();
        let output = Command::new(env!("CARGO_BIN_EXE_lsc"))
            .env_remove("LUCASH_LEVEL")
            .current_dir(directory.path())
            .args(["--verify", "main.lsh"])
            .output()
            .unwrap();
        (
            output.status.code(),
            String::from_utf8(output.stdout).unwrap(),
        )
    }

    #[test]
    fn verifies_symbolic_arguments_across_module_boundaries() {
        if Command::new("z3").arg("-version").output().is_err() {
            return;
        }
        for (binding, call) in [
            ("{ positive as safe }", "safe"),
            ("* as math", "math.positive"),
        ] {
            let source = format!(
                "# typed: strong\nimport {binding} from \"./lib.lsh\"\nfunction caller(n: number): boolean\n  requires n >= 0\n{{\n  if (n != 0) {{\n    {call} \"$n\"\n  }}\n  return 0\n}}\n"
            );
            let (status, output) = check(&source);
            assert_eq!(status, Some(0), "{output}");
            assert!(output.contains("proven `requires value > 0`"), "{output}");
            let (broken, error) = check(&source.replace("n != 0", "n == 0"));
            assert_eq!(broken, Some(1), "{error}");
            for part in [
                "main.lsh:7:",
                "lib.lsh:3",
                "counterexample: n=0",
                "requires value > 0",
            ] {
                assert!(error.contains(part), "{error}");
            }
        }
    }

    #[test]
    fn checks_local_calls_without_a_caller_contract() {
        if Command::new("z3").arg("-version").output().is_err() {
            return;
        }
        let source = "# typed: strong\nfunction need(x: number): boolean\n  requires x >= 1\n{\n  return 0\n}\nfunction caller(n: number): boolean {\n  const next: number = n + 1\n  need \"$next\"\n}\n";
        let (status, output) = check(source);
        assert_eq!(status, Some(1), "{output}");
        assert!(
            output.contains("main.lsh:9:") && output.contains("counterexample: n="),
            "{output}"
        );
    }

    #[test]
    fn imported_function_without_clauses_hides_a_local_precondition() {
        let source = "# typed: strong\nimport { any_number as accept } from \"./lib.lsh\"\nfunction accept(n: number): boolean\n  requires n > 0\n{\n  return 0\n}\nfunction caller(x: number): boolean { accept \"$x\"; }\n";
        assert_eq!(check(source), (Some(0), String::new()));
    }
}
