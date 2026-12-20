#[cfg(unix)]
use std::{fs, path::Path, process::Command};

use crate::{
    cli::Dispatch,
    cli_tests::{Run, run_with},
    resolve_tests::World,
    test_server::Server,
};
#[cfg(unix)]
use crate::{release::target, sha256, tree_tests::write_files};

/// A release server with the archive of one version, and the folders of
/// the world.
struct Releases {
    world: World,
    server: Server,
    data: tempfile::TempDir,
}

impl Releases {
    fn new() -> Self {
        Self {
            world: World::new(),
            server: Server::start(),
            data: tempfile::tempdir().unwrap(),
        }
    }

    #[cfg(unix)]
    fn archive_name() -> String {
        format!("lucash-{}", target().unwrap())
    }

    /// Serves the archive of a version and its `.sha256` file. A sum of
    /// `None` is the sum of the archive.
    #[cfg(unix)]
    fn publish(&self, version: &str, sum: Option<&str>) {
        let folder = tempfile::tempdir().unwrap();
        let files = folder.path().join("files");
        let script = format!("#!/bin/sh\necho \"lucash {version}\"\n");
        write_files(
            &files,
            &[
                ("lucash", &script),
                ("lsc", "#!/bin/sh\n"),
                ("LICENSE", "MIT\n"),
            ],
        );
        make_executable(&files.join("lucash"));
        let archive = folder.path().join("archive.tar.gz");
        let status = Command::new("tar")
            .arg("-czf")
            .arg(&archive)
            .arg("-C")
            .arg(&files)
            .args(["lucash", "lsc", "LICENSE"])
            .status()
            .unwrap();
        assert!(status.success());
        let bytes = fs::read(&archive).unwrap();
        let name = Self::archive_name();
        let sum = sum.map_or_else(|| sha256::hex(&bytes), str::to_owned);
        self.server
            .set(&format!("/v{version}/{name}.tar.gz"), 200, bytes);
        self.server.set(
            &format!("/v{version}/{name}.sha256"),
            200,
            format!("{sum}  {name}.tar.gz\n"),
        );
    }

    fn run(&self, words: &[&str]) -> Run {
        let data = self.data.path().display().to_string();
        run_with(
            &self.world,
            self.world.project.path(),
            &[
                ("LUCASH_RELEASES", self.server.base()),
                ("XDG_DATA_HOME", &data),
            ],
            words,
        )
    }

    #[cfg(unix)]
    fn version_folder(&self, version: &str) -> std::path::PathBuf {
        self.data.path().join("lucash/versions").join(version)
    }

    #[cfg(unix)]
    fn bin(&self) -> std::path::PathBuf {
        self.world.project.path().join("bin")
    }
}

#[cfg(unix)]
fn make_executable(path: &Path) {
    use std::os::unix::fs::PermissionsExt;
    fs::set_permissions(path, fs::Permissions::from_mode(0o755)).unwrap();
}

#[cfg(unix)]
#[test]
fn lv_lucash_install_unpacks_a_release_and_links_its_commands() {
    let releases = Releases::new();
    releases.publish("0.4.0", None);

    let result = releases.run(&["lv", "lucash", "install", "0.4.0"]);

    assert_eq!(result.errors, "");
    assert_eq!(result.dispatch, Dispatch::Exit(0));
    let folder = releases.version_folder("0.4.0");
    assert_eq!(
        result.output,
        format!(
            "installed lucash 0.4.0 in {}\nlinked lucash-0.4.0 and lsc-0.4.0 in {}\n",
            folder.display(),
            releases.bin().display()
        )
    );
    let link = releases.bin().join("lucash-0.4.0");
    assert_eq!(fs::read_link(&link).unwrap(), folder.join("lucash"));
    assert_eq!(
        fs::read_link(releases.bin().join("lsc-0.4.0")).unwrap(),
        folder.join("lsc")
    );
    let output = Command::new(&link).output().unwrap();
    assert_eq!(String::from_utf8(output.stdout).unwrap(), "lucash 0.4.0\n");
}

#[cfg(unix)]
#[test]
fn a_version_with_v_is_the_same_version() {
    let releases = Releases::new();
    releases.publish("0.4.0", None);

    let result = releases.run(&["lv", "lucash", "install", "v0.4.0"]);

    assert_eq!(result.dispatch, Dispatch::Exit(0), "{}", result.errors);
    assert!(releases.version_folder("0.4.0").join("lucash").is_file());
}

#[cfg(unix)]
#[test]
fn an_installed_version_needs_no_download() {
    let releases = Releases::new();
    releases.publish("0.4.0", None);
    releases.run(&["lv", "lucash", "install", "0.4.0"]);
    let requests = releases.server.requests().len();

    let result = releases.run(&["lv", "lucash", "install", "0.4.0"]);

    assert_eq!(result.dispatch, Dispatch::Exit(0), "{}", result.errors);
    assert_eq!(releases.server.requests().len(), requests);
}

#[cfg(unix)]
#[test]
fn an_archive_with_another_sha256_is_an_error_and_installs_nothing() {
    let releases = Releases::new();
    let wrong = "0".repeat(64);
    releases.publish("0.4.0", Some(&wrong));

    let result = releases.run(&["lv", "lucash", "install", "0.4.0"]);

    assert_eq!(result.dispatch, Dispatch::Exit(1));
    assert!(
        result.errors.ends_with(&format!(
            "but {}.sha256 has {wrong}\n",
            Releases::archive_name()
        )),
        "{}",
        result.errors
    );
    assert!(
        result
            .errors
            .starts_with("lv: the archive of lucash 0.4.0 has sha256 ")
    );
    assert!(!releases.version_folder("0.4.0").exists());
    assert!(!releases.bin().join("lucash-0.4.0").exists());
}

#[cfg(unix)]
#[test]
fn a_version_without_a_release_is_an_error() {
    let releases = Releases::new();

    let result = releases.run(&["lv", "lucash", "install", "9.9.9"]);

    assert_eq!(result.dispatch, Dispatch::Exit(1));
    assert_eq!(
        result.errors,
        format!(
            "lv: there is no release of lucash 9.9.9 for {} at {}/v9.9.9/{}.tar.gz\n",
            target().unwrap(),
            releases.server.base(),
            Releases::archive_name()
        )
    );
}

#[cfg(unix)]
#[test]
fn a_file_that_lv_did_not_write_blocks_the_link() {
    let releases = Releases::new();
    releases.publish("0.4.0", None);
    write_files(&releases.bin(), &[("lucash-0.4.0", "mine\n")]);

    let result = releases.run(&["lv", "lucash", "install", "0.4.0"]);

    assert_eq!(result.dispatch, Dispatch::Exit(1));
    assert_eq!(
        result.errors,
        format!(
            "lv: {} exists, and lv did not write it\n",
            releases.bin().join("lucash-0.4.0").display()
        )
    );
}

#[test]
fn lv_lucash_install_takes_a_full_version() {
    let releases = Releases::new();

    let result = releases.run(&["lv", "lucash", "install", "latest"]);

    assert_eq!(result.dispatch, Dispatch::Exit(1));
    assert_eq!(
        result.errors,
        "lv: lv lucash install takes a full version, such as 0.4.0, not \"latest\"\n"
    );
}

#[test]
fn lv_lucash_install_needs_the_network() {
    let releases = Releases::new();

    let result = releases.run(&["lv", "--offline", "lucash", "install", "0.4.0"]);

    assert_eq!(result.dispatch, Dispatch::Exit(1));
    assert_eq!(
        result.errors,
        "lv: lucash 0.4.0 is not installed, and lucash is offline\n"
    );
}

#[test]
fn lv_lucash_without_install_and_a_version_prints_its_usage() {
    let releases = Releases::new();

    for words in [&["lv", "lucash"][..], &["lv", "lucash", "remove", "0.4.0"]] {
        let result = releases.run(words);

        assert_eq!(result.dispatch, Dispatch::Exit(2));
        assert_eq!(result.errors, "lv: usage: lv lucash install VERSION\n");
    }
}
