//! One resolved version of a package: what `lucash.lock` and the index of
//! the cache record.

use crate::version::Version;

/// One resolved version of a package.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Resolved {
    /// The version.
    pub version: Version,
    /// The git tag of the version.
    pub tag: String,
    /// The commit of the tag.
    pub commit: String,
    /// The hash of the files of the version: `sha256:` and 64 hex digits.
    pub hash: String,
    /// Pins the extension kind in cache and lock records, preventing downgrade.
    pub extension: bool,
}

impl Resolved {
    /// Returns the fields as lines of TOML.
    pub fn to_toml(&self) -> String {
        let mut text = format!(
            "version = {}\ntag = {}\ncommit = {}\nhash = {}\n",
            quoted(&self.version.to_string()),
            quoted(&self.tag),
            quoted(&self.commit),
            quoted(&self.hash)
        );
        if self.extension {
            text.push_str("extension = 'lucash-v1'\n");
        }
        text
    }

    /// Reads the fields from a TOML table, and checks them. The hash names a
    /// folder of the cache, so it must be a hash and nothing else.
    pub fn from_table(table: &toml::Table) -> Result<Self, String> {
        let version =
            Version::parse(text(table, "version")?).ok_or("\"version\" is not a version")?;
        let tag = text(table, "tag")?;
        if Version::from_tag(tag) != Some(version) {
            return Err(format!("\"tag\" does not give version {version}"));
        }
        let commit = text(table, "commit")?;
        if !is_hex(commit, &[40, 64]) {
            return Err(String::from("\"commit\" is not a commit hash"));
        }
        let hash = text(table, "hash")?;
        if !is_hash(hash) {
            return Err(String::from("\"hash\" is not sha256: and 64 hex digits"));
        }
        let extension = match table.get("extension") {
            None => false,
            Some(value) if value.as_str() == Some("lucash-v1") => true,
            Some(_) => return Err("unknown locked extension ABI".into()),
        };
        Ok(Self {
            version,
            tag: tag.to_owned(),
            commit: commit.to_owned(),
            hash: hash.to_owned(),
            extension,
        })
    }
}

/// Returns `true` for `sha256:` and 64 lowercase hex digits.
pub fn is_hash(text: &str) -> bool {
    text.strip_prefix("sha256:")
        .is_some_and(|digits| is_hex(digits, &[64]))
}

/// Returns text as a TOML string.
pub fn quoted(text: &str) -> String {
    toml::Value::from(text).to_string()
}

fn text<'table>(table: &'table toml::Table, name: &str) -> Result<&'table str, String> {
    table
        .get(name)
        .and_then(toml::Value::as_str)
        .ok_or_else(|| format!("there is no text \"{name}\""))
}

fn is_hex(text: &str, lengths: &[usize]) -> bool {
    lengths.contains(&text.len())
        && text
            .bytes()
            .all(|byte| byte.is_ascii_digit() || (b'a'..=b'f').contains(&byte))
}
