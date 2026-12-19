//! The client of the checksum log: each `gh:` version that comes into the
//! cache gets a lookup in the log, and the cache keeps the newest head
//! that lucash verified.

use std::{
    fs,
    path::{Path, PathBuf},
};

use crate::{
    cache::write_whole,
    head::Head,
    http,
    json::Json,
    merkle::{Consistency, Hash, Inclusion, from_hex, leaf_hash},
    specifier::Specifier,
    tree::cannot,
};

const PAST: &str = "so it changed its past";

/// A checksum log.
pub struct SumLog<'log> {
    /// The base URL, such as `https://sum.lucash.org`.
    pub base: &'log str,
    /// The public key of the log: the raw 32 bytes, in base64.
    pub key: &'log str,
    /// The cache folder, which keeps the newest verified head.
    pub cache: &'log Path,
}

/// Returns the name of a `gh:` package in the log: `gh/{owner}/{repo}`,
/// in lowercase.
pub fn module(specifier: &Specifier) -> String {
    format!("gh/{}", specifier.path().to_lowercase())
}

struct Record {
    id: u64,
    hash: String,
    proof: Vec<Hash>,
    head: Head,
}

impl SumLog<'_> {
    /// Checks the hash of a version against the log: the signature of the
    /// head, the inclusion proof of the record, the hash, and the
    /// consistency of the head with the stored head.
    pub fn check(&self, module: &str, version: &str, hash: &str) -> Result<(), String> {
        let record = self.lookup(module, version)?;
        record.head.verify(self.key)?;
        let leaf = leaf_hash(format!("{module} {version} {}\n", record.hash).as_bytes());
        let inclusion = Inclusion {
            index: record.id,
            size: record.head.size,
            proof: &record.proof,
        };
        if !inclusion.verify(&leaf, &record.head.root) {
            return Err(format!(
                "the checksum log gave a proof for {module} {version} that is not valid"
            ));
        }
        if record.hash != hash {
            return Err(format!(
                "{module} {version} has hash {hash}, but the checksum log has {}",
                record.hash
            ));
        }
        self.advance(&record.head)
    }

    fn base(&self) -> &str {
        self.base.trim_end_matches('/')
    }

    fn lookup(&self, module: &str, version: &str) -> Result<Record, String> {
        let url = format!("{}/lookup/{module}@{version}", self.base());
        let text = http::text(&url)?
            .ok_or_else(|| format!("the checksum log has no record of {module} {version}"))?;
        record(&parse(&text)?).ok_or_else(|| {
            String::from("the checksum log gave a lookup without id, hash, proof, and head")
        })
    }

    /// Keeps the newest head. A larger head must extend the stored head,
    /// and a head of the same size must have the same root.
    fn advance(&self, head: &Head) -> Result<(), String> {
        let path = self.head_path();
        let Some(stored) = stored(&path)? else {
            return save(&path, head);
        };
        if head.size < stored.size {
            let sizes = format!("from {} to {}", stored.size, head.size);
            return Err(format!("the checksum log shrank {sizes} records, {PAST}"));
        }
        if head.size == stored.size {
            if head.root == stored.root {
                return Ok(());
            }
            let size = head.size;
            return Err(format!(
                "the checksum log has two roots for {size} records, {PAST}"
            ));
        }
        let proof = self.consistency(stored.size, head.size)?;
        let consistency = Consistency {
            old: stored.size,
            new: head.size,
            proof: &proof,
        };
        if !consistency.verify(&stored.root, &head.root) {
            let old = stored.size;
            return Err(format!(
                "the checksum log is not consistent with its earlier head of {old} records, {PAST}"
            ));
        }
        save(&path, head)
    }

    fn consistency(&self, old: u64, new: u64) -> Result<Vec<Hash>, String> {
        let url = format!("{}/proof/consistency?old={old}&new={new}", self.base());
        let text = http::text(&url)?.ok_or_else(|| {
            format!("the checksum log has no consistency proof from {old} to {new} records")
        })?;
        hashes(parse(&text)?.get("proof"))
            .ok_or_else(|| String::from("the checksum log gave a consistency proof without hashes"))
    }

    /// The file of the stored head: `sum/<host of the log>/latest` in the
    /// cache, so that each log keeps its own head.
    fn head_path(&self) -> PathBuf {
        let base = self.base();
        let host = base.split_once("://").map_or(base, |(_scheme, rest)| rest);
        let name: String = host
            .chars()
            .map(|character| {
                if character.is_ascii_alphanumeric() || ".-".contains(character) {
                    character
                } else {
                    '_'
                }
            })
            .collect();
        self.cache.join("sum").join(name).join("latest")
    }
}

fn parse(text: &str) -> Result<Json, String> {
    Json::parse(text)
        .map_err(|_error| String::from("the checksum log gave an answer that is not valid JSON"))
}

fn record(json: &Json) -> Option<Record> {
    Some(Record {
        id: json.get("id")?.as_u64()?,
        hash: json.get("hash")?.as_str()?.to_owned(),
        proof: hashes(json.get("proof"))?,
        head: Head::from_json(json.get("head")?).ok()?,
    })
}

fn hashes(value: Option<&Json>) -> Option<Vec<Hash>> {
    value?
        .as_list()?
        .iter()
        .map(|item| from_hex(item.as_str()?))
        .collect()
}

fn stored(path: &Path) -> Result<Option<Head>, String> {
    match fs::read_to_string(path) {
        Ok(text) => Json::parse(&text)
            .ok()
            .and_then(|json| Head::from_json(&json).ok())
            .map(Some)
            .ok_or_else(|| format!("{} is not a valid head; remove it", path.display())),
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(None),
        Err(error) => Err(cannot("read", path, &error)),
    }
}

fn save(path: &Path, head: &Head) -> Result<(), String> {
    if let Some(folder) = path.parent() {
        fs::create_dir_all(folder).map_err(|error| cannot("write", folder, &error))?;
    }
    write_whole(path, &head.to_json())
}
