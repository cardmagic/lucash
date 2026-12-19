//! A checksum log for tests: signed heads, lookups with inclusion proofs,
//! and consistency proofs on a local HTTP server, as `sum.lucash.org`
//! gives them.

use std::sync::Mutex;

use ed25519_dalek::SigningKey;

use crate::{
    head_tests::{base64, signed},
    merkle::{Hash, leaf_hash, to_hex},
    test_log,
    test_server::Server,
    tree,
    tree_tests::write_files,
};

/// A local checksum log.
pub struct Log {
    pub server: Server,
    signing: SigningKey,
    records: Mutex<Vec<(String, String, String)>>,
}

impl Log {
    /// A log that signs with a key from a seed.
    pub fn new(seed: u8) -> Self {
        Self {
            server: Server::start(),
            signing: SigningKey::from_bytes(&[seed; 32]),
            records: Mutex::default(),
        }
    }

    /// The public key of the log, in base64.
    pub fn key(&self) -> String {
        base64(&self.signing.verifying_key().to_bytes())
    }

    /// Appends a record, and serves the tree with all records.
    pub fn add(&self, module: &str, version: &str, hash: &str) {
        let mut records = self.records.lock().unwrap();
        records.push((module.to_owned(), version.to_owned(), hash.to_owned()));
        let size = records.len();
        drop(records);
        self.serve(size);
    }

    /// Changes the hash of a record, and serves the tree with all records.
    pub fn rewrite(&self, index: usize, hash: &str) {
        let mut records = self.records.lock().unwrap();
        records[index].2 = hash.to_owned();
        let size = records.len();
        drop(records);
        self.serve(size);
    }

    /// Serves the tree of the first `size` records: the head, a lookup
    /// for each of them, and each consistency proof to `size`.
    pub fn serve(&self, size: usize) {
        let records = self.records.lock().unwrap()[..size].to_vec();
        let leaves: Vec<Hash> = records
            .iter()
            .map(|(module, version, hash)| {
                leaf_hash(format!("{module} {version} {hash}\n").as_bytes())
            })
            .collect();
        let head = signed(
            &self.signing,
            u64::try_from(size).unwrap(),
            &to_hex(&test_log::root(&leaves)),
        );
        self.server.set("/latest", 200, head.to_json());
        for (index, (module, version, hash)) in records.iter().enumerate() {
            let proof = hex_list(&test_log::inclusion(index, &leaves));
            let lookup = format!(
                "{{\"id\":{index},\"module\":\"{module}\",\"version\":\"{version}\",\"hash\":\"{hash}\",\"proof\":{proof},\"head\":{}}}",
                head.to_json()
            );
            self.server
                .set(&format!("/lookup/{module}@{version}"), 200, lookup);
        }
        for old in 1..size {
            let proof = hex_list(&test_log::consistency(old, &leaves));
            self.server.set(
                &format!("/proof/consistency?old={old}&new={size}"),
                200,
                format!("{{\"proof\":{proof}}}"),
            );
        }
    }

    /// The JSON of the head of the log, as `/latest` serves it.
    pub fn head_json(&self) -> String {
        let records = self.records.lock().unwrap().clone();
        let leaves: Vec<Hash> = records
            .iter()
            .map(|(module, version, hash)| {
                leaf_hash(format!("{module} {version} {hash}\n").as_bytes())
            })
            .collect();
        let size = u64::try_from(leaves.len()).unwrap();
        signed(&self.signing, size, &to_hex(&test_log::root(&leaves))).to_json()
    }

    /// The paths of the requests to the log.
    pub fn requests(&self) -> Vec<String> {
        self.server.requests()
    }
}

fn hex_list(hashes: &[Hash]) -> String {
    let items: Vec<String> = hashes
        .iter()
        .map(|hash| format!("\"{}\"", to_hex(hash)))
        .collect();
    format!("[{}]", items.join(","))
}

/// The tree hash of files.
pub fn hash_of(files: &[(&str, &str)]) -> String {
    let folder = tempfile::tempdir().unwrap();
    write_files(folder.path(), files);
    tree::hash(folder.path()).unwrap()
}
