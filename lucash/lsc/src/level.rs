//! The type level of a file, from its `# typed:` directive.

/// The rules that `lsc` checks in a file. Each level keeps the rules of the
/// levels below it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Level {
    /// Type errors in typed code. The default.
    Basic,
    /// Also each declaration without a type.
    Strict,
    /// Also each value of an unknown type.
    Strong,
}

impl Level {
    /// Returns the name of the level, as the directive writes it.
    pub const fn name(self) -> &'static str {
        match self {
            Self::Basic => "basic",
            Self::Strict => "strict",
            Self::Strong => "strong",
        }
    }
}

/// Returns the level that the directive on line 1, or on line 2 after a
/// shebang, sets.
pub fn level(source: &str) -> Level {
    let mut lines = source.lines();
    let first = lines.next().unwrap_or_default();
    let directive = if first.starts_with("#!") {
        lines.next().unwrap_or_default()
    } else {
        first
    };
    match directive.trim() {
        "# typed: strict" => Level::Strict,
        "# typed: strong" => Level::Strong,
        _ => Level::Basic,
    }
}
