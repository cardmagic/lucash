//! Runs the `lucash` binary under the names `lv` and `lvx`, through
//! symlinks in a temporary directory.
#![cfg(unix)]

#[cfg(test)]
mod lv {
    use std::{fs, path::Path};

    use assert_cmd::Command;

    /// A folder with `lv` and `lvx` symlinks to the binary.
    pub struct Names {
        pub folder: tempfile::TempDir,
    }

    impl Names {
        pub fn new() -> Self {
            let folder = tempfile::tempdir().unwrap();
            let binary = assert_cmd::cargo::cargo_bin!("lucash");
            for name in ["lv", "lvx"] {
                std::os::unix::fs::symlink(binary, folder.path().join(name)).unwrap();
            }
            Self { folder }
        }

        pub fn command(&self, name: &str, directory: &Path) -> Command {
            let mut command = Command::new(self.folder.path().join(name));
            command
                .current_dir(directory)
                .env_remove("LUCASH_OFFLINE")
                .env_remove("LUCASH_LEVEL");
            command
        }
    }

    #[test]
    fn lv_run_runs_a_script_the_same_as_lucash() {
        let names = Names::new();
        let project = tempfile::tempdir().unwrap();
        fs::write(
            project.path().join("greet.lsh"),
            "function greet(name: string) {\n  echo \"hello $name\"\n}\ngreet \"$1\"\n",
        )
        .unwrap();

        names
            .command("lv", project.path())
            .args(["run", "greet.lsh", "web1"])
            .assert()
            .code(0)
            .stdout("hello web1\n");
    }

    #[test]
    fn lv_without_a_command_prints_the_usage_and_exits_with_status_2() {
        let names = Names::new();
        let project = tempfile::tempdir().unwrap();

        let output = names.command("lv", project.path()).output().unwrap();

        assert_eq!(output.status.code(), Some(2));
        assert!(
            String::from_utf8_lossy(&output.stderr).starts_with("usage: lv "),
            "{}",
            String::from_utf8_lossy(&output.stderr)
        );
    }

    #[test]
    fn lucash_add_runs_the_script_file_named_add() {
        let project = tempfile::tempdir().unwrap();
        fs::write(project.path().join("add"), "echo \"the add script $1\"\n").unwrap();

        Command::new(assert_cmd::cargo::cargo_bin!("lucash"))
            .current_dir(project.path())
            .args(["add", "one"])
            .assert()
            .code(0)
            .stdout("the add script one\n");
    }
}
