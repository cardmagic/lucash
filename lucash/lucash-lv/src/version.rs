//! Versions from git tags, and semver ranges.

use std::fmt;

/// A version: three numbers, as in the tag `v1.4.0`.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Version {
    /// The first number.
    pub major: u64,
    /// The second number.
    pub minor: u64,
    /// The third number.
    pub patch: u64,
}

impl Version {
    /// Parses `1.4.0`.
    pub fn parse(text: &str) -> Option<Self> {
        let partial = Partial::parse(text)?;
        (partial.given == Level::Patch).then_some(partial.version)
    }

    /// Parses a tag: `v1.4.0` or `1.4.0`. Each other tag gives `None`.
    pub fn from_tag(tag: &str) -> Option<Self> {
        Self::parse(tag.strip_prefix('v').unwrap_or(tag))
    }

    /// Returns the next version at a level, with zeros after it.
    const fn bumped(self, level: Level) -> Self {
        match level {
            Level::Major => Self::new(self.major.saturating_add(1), 0, 0),
            Level::Minor => Self::new(self.major, self.minor.saturating_add(1), 0),
            Level::Patch => Self::new(self.major, self.minor, self.patch.saturating_add(1)),
        }
    }

    const fn new(major: u64, minor: u64, patch: u64) -> Self {
        Self {
            major,
            minor,
            patch,
        }
    }
}

impl fmt::Display for Version {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(formatter, "{}.{}.{}", self.major, self.minor, self.patch)
    }
}

/// A semver range: comparisons that a version must all match.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Range {
    text: String,
    bounds: Vec<Bound>,
}

impl Range {
    /// Parses a range, such as `^1.2`, `~2.1`, `>=1.7 <2`, or `*`. Spaces or
    /// commas join comparisons, and a version must match each of them.
    pub fn parse(text: &str) -> Result<Self, String> {
        let bounds: Option<Vec<Vec<Bound>>> = text
            .split([',', ' '])
            .filter(|token| !token.is_empty())
            .map(comparison)
            .collect();
        let bounds = bounds.ok_or_else(|| format!("\"{text}\" is not a version range"))?;
        Ok(Self {
            text: text.to_owned(),
            bounds: bounds.into_iter().flatten().collect(),
        })
    }

    /// Returns the text of the range.
    pub fn text(&self) -> &str {
        &self.text
    }

    /// Returns `true` if the version matches each comparison of the range.
    pub fn matches(&self, version: Version) -> bool {
        self.bounds.iter().all(|bound| match *bound {
            Bound::AtLeast(low) => version >= low,
            Bound::Below(high) => version < high,
        })
    }

    /// Returns the highest version that matches.
    pub fn best(&self, versions: impl IntoIterator<Item = Version>) -> Option<Version> {
        versions
            .into_iter()
            .filter(|version| self.matches(*version))
            .max()
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Bound {
    AtLeast(Version),
    Below(Version),
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
enum Level {
    Major,
    Minor,
    Patch,
}

/// A version with one, two, or three numbers, such as `1.2`. The missing
/// numbers are zero.
struct Partial {
    version: Version,
    given: Level,
}

impl Partial {
    fn parse(text: &str) -> Option<Self> {
        let numbers: Option<Vec<u64>> = text.split('.').map(number).collect();
        let (version, given) = match numbers?.as_slice() {
            [major] => (Version::new(*major, 0, 0), Level::Major),
            [major, minor] => (Version::new(*major, *minor, 0), Level::Minor),
            [major, minor, patch] => (Version::new(*major, *minor, *patch), Level::Patch),
            _ => return None,
        };
        Some(Self { version, given })
    }

    /// The first level that is not zero, or the last level that the text
    /// gives: a caret range can change only the levels after it.
    fn caret(&self) -> Level {
        let Version {
            major,
            minor,
            patch,
        } = self.version;
        [
            (Level::Major, major),
            (Level::Minor, minor),
            (Level::Patch, patch),
        ]
        .into_iter()
        .filter(|(level, _number)| *level <= self.given)
        .find(|(_level, number)| *number != 0)
        .map_or(self.given, |(level, _number)| level)
    }

    /// A tilde range can change the patch, or the minor for a major alone.
    fn tilde(&self) -> Level {
        if self.given == Level::Major {
            Level::Major
        } else {
            Level::Minor
        }
    }
}

fn number(text: &str) -> Option<u64> {
    if text.is_empty() || !text.bytes().all(|byte| byte.is_ascii_digit()) {
        return None;
    }
    text.parse().ok()
}

/// Returns the bounds of one comparison, such as `>=1.7` or `^1`.
fn comparison(token: &str) -> Option<Vec<Bound>> {
    if token == "*" {
        return Some(Vec::new());
    }
    let operator_length = token
        .find(|character: char| character.is_ascii_digit() || character == 'v')
        .unwrap_or(token.len());
    let (operator, rest) = token.split_at_checked(operator_length)?;
    let partial = Partial::parse(rest.strip_prefix('v').unwrap_or(rest))?;
    let low = partial.version;
    let next = low.bumped(partial.given);
    let bounds = match operator {
        "" | "=" => vec![Bound::AtLeast(low), Bound::Below(next)],
        ">=" => vec![Bound::AtLeast(low)],
        ">" => vec![Bound::AtLeast(next)],
        "<" => vec![Bound::Below(low)],
        "<=" => vec![Bound::Below(next)],
        "^" => vec![
            Bound::AtLeast(low),
            Bound::Below(low.bumped(partial.caret())),
        ],
        "~" => vec![
            Bound::AtLeast(low),
            Bound::Below(low.bumped(partial.tilde())),
        ],
        _ => return None,
    };
    Some(bounds)
}
