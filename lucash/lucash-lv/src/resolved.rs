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
    /// The hash of the files of the version.
    pub sha256: String,
}

impl Resolved {
    /// Returns the fields as lines of TOML.
    pub fn to_toml(&self) -> String {
        format!(
            "version = {}\ntag = {}\ncommit = {}\nsha256 = {}\n",
            quoted(&self.version.to_string()),
            quoted(&self.tag),
            quoted(&self.commit),
            quoted(&self.sha256)
        )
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
        let sha256 = text(table, "sha256")?;
        if !is_hex(sha256, &[64]) {
            return Err(String::from("\"sha256\" is not a sha256 hash"));
        }
        Ok(Self {
            version,
            tag: tag.to_owned(),
            commit: commit.to_owned(),
            sha256: sha256.to_owned(),
        })
    }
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
