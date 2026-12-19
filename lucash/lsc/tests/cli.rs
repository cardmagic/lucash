//! Runs the `lsc` binary on scripts in a temporary directory.

#[cfg(test)]
mod cli {
    use std::fs;

    use assert_cmd::Command;

    fn lsc_in(directory: &tempfile::TempDir) -> Command {
        let mut command = Command::new(assert_cmd::cargo::cargo_bin!("lsc"));
        command.current_dir(directory.path());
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
            .stderr("usage: lsc FILE...\n");
    }
}
