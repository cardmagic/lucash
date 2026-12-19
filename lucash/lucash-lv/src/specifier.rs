//! Package specifiers: `gh:owner/repo@range` and `git:host/path@range`.

use crate::version::Range;

/// A package specifier of an import, `lv add`, or `lvx`.
#[derive(Clone, Debug)]
pub struct Specifier {
    package: String,
    host: String,
    path: String,
    range: Range,
    file: Option<String>,
}

const SHAPE: &str = "a package specifier is gh:owner/repo@range or git:host/path@range";

/// Returns `true` if the text of an import names a package.
pub fn is_package(text: &str) -> bool {
    text.starts_with("gh:") || text.starts_with("git:")
}

impl Specifier {
    /// Parses a specifier. A specifier without `@range` takes each version.
    /// A path after the range names a file of the package.
    pub fn parse(text: &str) -> Result<Self, String> {
        let shape = || String::from(SHAPE);
        let scheme = ["gh:", "git:"]
            .into_iter()
            .find(|scheme| text.starts_with(scheme))
            .ok_or_else(shape)?;
        let rest = text.strip_prefix(scheme).unwrap_or(text);
        let (source, version) = rest
            .split_once('@')
            .map_or((rest, None), |(source, version)| (source, Some(version)));
        let (range_text, file) = version
            .map_or(Some(("*", None)), split_file)
            .ok_or_else(shape)?;
        let (host, path) = location(scheme, source).ok_or_else(shape)?;
        let package = match version {
            Some(_) => format!("{scheme}{source}@{range_text}"),
            None => format!("{scheme}{source}"),
        };
        Ok(Self {
            package,
            host,
            path,
            range: Range::parse(range_text)?,
            file,
        })
    }

    /// The specifier without the file: the key of the package in
    /// `lucash.lock`.
    pub fn package(&self) -> &str {
        &self.package
    }

    /// Returns `true` for a `gh:` specifier.
    pub fn is_github(&self) -> bool {
        self.package.starts_with("gh:")
    }

    /// The host of the git repository.
    pub fn host(&self) -> &str {
        &self.host
    }

    /// The path of the git repository on its host.
    pub fn path(&self) -> &str {
        &self.path
    }

    /// The host and the path: `github.com/acme/retry`.
    pub fn source(&self) -> String {
        format!("{}/{}", self.host, self.path)
    }

    /// The range of versions.
    pub const fn range(&self) -> &Range {
        &self.range
    }

    /// The file in the package that the specifier names, if any.
    pub fn file(&self) -> Option<&str> {
        self.file.as_deref()
    }

    /// The name of the package: the last part of its path, without `.git`.
    pub fn name(&self) -> &str {
        let last = self.path.rsplit('/').next().unwrap_or(&self.path);
        last.strip_suffix(".git").unwrap_or(last)
    }

    /// The URL that git fetches from: the host, or the base of a git
    /// mirror. A mirror base without `://` is a folder.
    pub fn url(&self, mirror: Option<&str>) -> String {
        let Some(base) = mirror.map(|base| base.trim_end_matches('/')) else {
            return format!("https://{}/{}", self.host, self.path);
        };
        let scheme = if base.contains("://") { "" } else { "file://" };
        format!("{scheme}{base}/{}/{}", self.host, self.path)
    }
}

/// Splits the text after `@` into the range and the file, if any.
fn split_file(version: &str) -> Option<(&str, Option<String>)> {
    let Some((range, file)) = version.split_once('/') else {
        return Some((version, None));
    };
    file.split('/')
        .all(|part| is_name(part, ""))
        .then(|| (range, Some(file.to_owned())))
}

/// Returns the host and the path of a source.
fn location(scheme: &str, source: &str) -> Option<(String, String)> {
    let (first, rest) = source.split_once('/')?;
    let valid = rest.split('/').all(|part| is_name(part, ""));
    match scheme {
        "gh:" if valid && is_name(first, "") && !rest.contains('/') => {
            Some((String::from("github.com"), source.to_owned()))
        }
        "git:" if valid && is_name(first, ":") => Some((first.to_owned(), rest.to_owned())),
        _ => None,
    }
}

/// Returns `true` for a part of a path: letters, digits, `.`, `-`, `_`, and
/// the extra characters, but not `.` or `..` alone.
fn is_name(part: &str, extra: &str) -> bool {
    let allowed = |character: char| {
        character.is_ascii_alphanumeric() || "._-".contains(character) || extra.contains(character)
    };
    !part.is_empty() && part != "." && part != ".." && part.chars().all(allowed)
}
