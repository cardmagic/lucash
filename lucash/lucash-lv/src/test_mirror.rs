//! A local git mirror for tests: one repository per source, in folders
//! named like `<base>/github.com/acme/retry`.

use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
};

/// A folder of git repositories with tags.
pub struct Mirror {
    root: tempfile::TempDir,
}

impl Mirror {
    pub fn new() -> Self {
        Self {
            root: tempfile::tempdir().unwrap(),
        }
    }

    /// The base for `LUCASH_GIT_MIRROR`.
    pub fn base(&self) -> String {
        self.root.path().to_string_lossy().into_owned()
    }

    pub fn repository(&self, source: &str) -> PathBuf {
        self.root.path().join(source)
    }

    /// Makes the files the whole tree of a new commit, and points the tag
    /// at it. A tag that exists moves.
    pub fn publish(&self, source: &str, tag: &str, files: &[(&str, &str)]) {
        let repository = self.repository(source);
        if !repository.join(".git").exists() {
            fs::create_dir_all(&repository).unwrap();
            git(&repository, &["init", "--quiet", "--initial-branch=main"]);
        }
        for entry in fs::read_dir(&repository).unwrap() {
            let path = entry.unwrap().path();
            if path.file_name().unwrap() != ".git" {
                remove(&path);
            }
        }
        for (name, contents) in files {
            let path = repository.join(name);
            fs::create_dir_all(path.parent().unwrap()).unwrap();
            fs::write(path, contents).unwrap();
        }
        git(&repository, &["add", "--all"]);
        git(
            &repository,
            &["commit", "--quiet", "--allow-empty", "-m", tag],
        );
        git(&repository, &["tag", "--force", tag]);
    }
}

fn remove(path: &Path) {
    if path.is_dir() {
        fs::remove_dir_all(path).unwrap();
    } else {
        fs::remove_file(path).unwrap();
    }
}

/// Runs git without the settings of the user.
pub fn git(folder: &Path, arguments: &[&str]) {
    let status = Command::new("git")
        .current_dir(folder)
        .env("GIT_CONFIG_GLOBAL", "/dev/null")
        .env("GIT_CONFIG_NOSYSTEM", "1")
        .args([
            "-c",
            "user.name=lv test",
            "-c",
            "user.email=lv@example.com",
            "-c",
            "commit.gpgsign=false",
            "-c",
            "tag.gpgsign=false",
        ])
        .args(arguments)
        .status()
        .unwrap();
    assert!(status.success(), "git {arguments:?} failed");
}
