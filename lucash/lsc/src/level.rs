//! The type level of a file, from its `# typed:` directive.

/// The rules that `lsc` checks in a file.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Level {
    /// Type errors in typed code. The default.
    Basic,
    /// Also each declaration without a type.
    Strict,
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
    if directive.trim() == "# typed: strict" {
        Level::Strict
    } else {
        Level::Basic
    }
}
