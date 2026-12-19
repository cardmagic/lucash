//! A module proxy for tests: list, info, and tar answers on a local HTTP
//! server, as `proxy.lucash.org` gives them.

use std::{collections::HashMap, fs, process::Command, sync::Mutex};

use crate::{sha256, test_server::Server, tree_tests::write_files};

/// A local module proxy.
pub struct Proxy {
    pub server: Server,
    versions: Mutex<HashMap<String, Vec<String>>>,
}

impl Proxy {
    pub fn new() -> Self {
        Self {
            server: Server::start(),
            versions: Mutex::default(),
        }
    }

    /// Serves a version of `owner/repo` with files, and returns its commit.
    pub fn publish(&self, path: &str, version: &str, files: &[(&str, &str)]) -> String {
        let commit: String = sha256::hex(format!("{path}@{version}").as_bytes())
            .chars()
            .take(40)
            .collect();
        let folder = tempfile::tempdir().unwrap();
        let top = format!("repo-{commit}");
        write_files(&folder.path().join(&top), files);
        let archive = folder.path().join("archive.tar");
        let status = Command::new("tar")
            .arg("-cf")
            .arg(&archive)
            .arg("-C")
            .arg(folder.path())
            .arg(&top)
            .status()
            .unwrap();
        assert!(status.success());
        let module = format!("/gh/{path}/@v");
        self.server.set(
            &format!("{module}/{version}.info"),
            200,
            format!("{{\"Version\":\"{version}\",\"Commit\":\"{commit}\",\"Time\":\"2026-12-19T00:00:00Z\"}}"),
        );
        self.server.set(
            &format!("{module}/{version}.tar"),
            200,
            fs::read(&archive).unwrap(),
        );
        self.add_version(path, version);
        commit
    }

    /// Adds a version to the list of `owner/repo`.
    pub fn add_version(&self, path: &str, version: &str) {
        let mut versions = self.versions.lock().unwrap();
        let list = versions.entry(path.to_owned()).or_default();
        list.push(version.to_owned());
        list.sort();
        let text = format!("{}\n", list.join("\n"));
        drop(versions);
        self.server.set(&format!("/gh/{path}/@v/list"), 200, text);
    }

    /// The paths of the requests to the proxy.
    pub fn requests(&self) -> Vec<String> {
        self.server.requests()
    }
}
