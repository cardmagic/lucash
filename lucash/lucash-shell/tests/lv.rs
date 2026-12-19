//! Runs the `lucash` binary under the names `lv` and `lvx`, through
//! symlinks in a temporary directory.
#![cfg(unix)]

#[cfg(test)]
mod lv {
    use std::{fs, path::Path};

    use assert_cmd::Command;

    /// Commits files as a tag of a source in a mirror folder.
    fn publish(mirror: &Path, source: &str, tag: &str, files: &[(&str, &str)]) {
        let repository = mirror.join(source);
        fs::create_dir_all(&repository).unwrap();
        for (name, contents) in files {
            let path = repository.join(name);
            fs::create_dir_all(path.parent().unwrap()).unwrap();
            fs::write(path, contents).unwrap();
        }
        for arguments in [
            &["init", "--quiet"][..],
            &["add", "--all"],
            &["commit", "--quiet", "-m", tag],
            &["tag", tag],
        ] {
            let status = std::process::Command::new("git")
                .current_dir(&repository)
                .env("GIT_CONFIG_GLOBAL", "/dev/null")
                .env("GIT_CONFIG_NOSYSTEM", "1")
                .args(["-c", "user.name=lv", "-c", "user.email=lv@example.com"])
                .args(["-c", "commit.gpgsign=false", "-c", "tag.gpgsign=false"])
                .args(arguments)
                .status()
                .unwrap();
            assert!(status.success());
        }
    }

    /// A mirror with a deploy package that has a module and a command, and
    /// a cache, a project, and a folder for commands.
    struct Packages {
        mirror: tempfile::TempDir,
        cache: tempfile::TempDir,
        project: tempfile::TempDir,
        bin: tempfile::TempDir,
    }

    impl Packages {
        fn new() -> Self {
            let mirror = tempfile::tempdir().unwrap();
            publish(
                mirror.path(),
                "github.com/acme/deploy",
                "v1.0.0",
                &[
                    ("lucash.toml", "[bin]\ndeploy = \"bin/deploy.lsh\"\n"),
                    (
                        "mod.lsh",
                        "export function deploy(host: string) {\n  echo \"deploy $host\"\n}\n",
                    ),
                    (
                        "bin/deploy.lsh",
                        "import { deploy } from \"../mod.lsh\"\ndeploy \"$1\"\n",
                    ),
                ],
            );
            Self {
                mirror,
                cache: tempfile::tempdir().unwrap(),
                project: tempfile::tempdir().unwrap(),
                bin: tempfile::tempdir().unwrap(),
            }
        }

        fn command(&self, names: &Names, name: &str) -> Command {
            let mut command = names.command(name, self.project.path());
            command
                .env("LUCASH_CACHE", self.cache.path())
                .env("LUCASH_GIT_MIRROR", self.mirror.path())
                .env("LUCASH_PROXY", "direct")
                .env("LUCASH_SUMDB", "off")
                .env("LUCASH_BIN", self.bin.path());
            command
        }
    }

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

    #[test]
    fn lvx_runs_the_command_of_a_package_without_an_install() {
        let names = Names::new();
        let packages = Packages::new();

        packages
            .command(&names, "lvx")
            .args(["gh:acme/deploy@^1", "web1"])
            .assert()
            .code(0)
            .stdout("deploy web1\n");
    }

    #[test]
    fn a_command_that_lv_tool_install_writes_runs_the_package() {
        let names = Names::new();
        let packages = Packages::new();

        packages
            .command(&names, "lv")
            .args(["tool", "install", "gh:acme/deploy@^1"])
            .assert()
            .code(0);

        Command::new(packages.bin.path().join("deploy"))
            .arg("web2")
            .assert()
            .code(0)
            .stdout("deploy web2\n");
    }

    #[test]
    fn lv_add_then_an_offline_run_imports_the_package_from_the_cache() {
        let names = Names::new();
        let packages = Packages::new();
        fs::write(
            packages.project.path().join("main.lsh"),
            "import { deploy } from \"gh:acme/deploy@^1\"\ndeploy web3\n",
        )
        .unwrap();

        packages
            .command(&names, "lv")
            .args(["add", "gh:acme/deploy@^1"])
            .assert()
            .code(0)
            .stdout("added deploy = \"gh:acme/deploy@^1\" (1.0.0)\n");
        fs::remove_dir_all(packages.mirror.path().join("github.com")).unwrap();

        packages
            .command(&names, "lv")
            .args(["--offline", "run", "main.lsh"])
            .assert()
            .code(0)
            .stdout("deploy web3\n");
    }

    #[test]
    fn a_git_fetch_keeps_the_line_ends_of_the_repository_when_git_would_change_them() {
        let names = Names::new();
        let packages = Packages::new();
        let config = packages.bin.path().join("gitconfig");
        fs::write(&config, "[core]\n\tautocrlf = true\n").unwrap();

        packages
            .command(&names, "lv")
            .env("GIT_CONFIG_GLOBAL", &config)
            .args(["add", "gh:acme/deploy@^1"])
            .assert()
            .code(0);

        let folder = fs::read_dir(packages.cache.path().join("packages"))
            .unwrap()
            .next()
            .unwrap()
            .unwrap()
            .path();
        let module = fs::read_to_string(folder.join("mod.lsh")).unwrap();
        assert!(!module.contains('\r'), "{module:?}");
    }
}
