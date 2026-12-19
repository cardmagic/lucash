//! `lv search TERM`: the packages of the module proxy whose path holds a
//! term.

use crate::{
    http,
    settings::{Mode, Settings},
};

/// Returns the lines of the search of the module proxy: one package per
/// line, as `gh:owner/repo vX.Y.Z`. A search without a match is an error.
pub fn search(settings: &Settings, term: &str) -> Result<String, String> {
    if !is_term(term) {
        return Err(String::from(
            "a search term has 1 to 100 letters, digits, \".\", \"_\", \"-\", or \"/\"",
        ));
    }
    if settings.mode != Mode::Online {
        return Err(String::from(
            "lv search needs the network, but lucash is offline",
        ));
    }
    let base = settings
        .proxy
        .as_deref()
        .ok_or("lv search needs the module proxy, but LUCASH_PROXY is direct")?
        .trim_end_matches('/');
    let lines = http::text(&format!("{base}/search?q={term}"))?
        .ok_or_else(|| format!("the module proxy at {base} has no search"))?;
    if lines.trim().is_empty() {
        return Err(format!("no package of the module proxy matches \"{term}\""));
    }
    Ok(lines)
}

/// Returns `true` for a term of 1 to 100 letters, digits, `.`, `_`, `-`,
/// and `/`. Such a term needs no escape in a URL.
fn is_term(term: &str) -> bool {
    let allowed = |character: char| character.is_ascii_alphanumeric() || "._-/".contains(character);
    (1..=100).contains(&term.len()) && term.chars().all(allowed)
}
