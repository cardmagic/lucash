//! The `# lsc-expect-error` comment: it allows each type error on the next
//! line. A comment without an error on the next line is itself an error, so
//! an old comment cannot stay after a fix.

use crate::Diagnostic;

const COMMENT: &str = "# lsc-expect-error";

/// Removes each error that a comment allows, and adds an error for each
/// comment that allows no error.
pub fn apply(file: &str, source: &str, diagnostics: Vec<Diagnostic>) -> Vec<Diagnostic> {
    let comments = comments(source);
    let (allowed, mut kept): (Vec<Diagnostic>, Vec<Diagnostic>) =
        diagnostics.into_iter().partition(|diagnostic| {
            diagnostic.is_error()
                && diagnostic
                    .line()
                    .is_some_and(|line| comments.iter().any(|comment| comment.line + 1 == line))
        });
    kept.extend(
        comments
            .iter()
            .filter(|comment| {
                !allowed
                    .iter()
                    .any(|diagnostic| diagnostic.line() == Some(comment.line + 1))
            })
            .map(|comment| {
                let message =
                    format!("`{COMMENT}` has no type error on the next line; remove the comment");
                Diagnostic::at(file, comment.line, comment.column, message)
            }),
    );
    kept
}

pub fn has_unexpected(source: &str, diagnostics: &[Diagnostic]) -> bool {
    let comments = comments(source);
    diagnostics.iter().any(|diagnostic| {
        !comments
            .iter()
            .any(|comment| diagnostic.line() == Some(comment.line + 1))
    })
}

struct Comment {
    line: usize,
    column: usize,
}

fn comments(source: &str) -> Vec<Comment> {
    source
        .lines()
        .zip(1..)
        .filter_map(|(text, line)| {
            let comment = text.trim_start();
            let rest = comment.strip_prefix(COMMENT)?;
            if !rest.is_empty() && !rest.starts_with([':', ' ']) {
                return None;
            }
            let column = text.chars().count() - comment.chars().count() + 1;
            Some(Comment { line, column })
        })
        .collect()
}
