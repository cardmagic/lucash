//! The strong rules inside `[[ … ]]`, `case`, and redirects.

use std::collections::BTreeSet;

use brush_parser::ast::{
    BinaryPredicate, CaseClauseCommand, ExtendedTestExpr, IoFileRedirectTarget, IoRedirect, Word,
};

use crate::{
    Diagnostic,
    calls::Found,
    expansions,
    strong::{at_word, indirect_errors, split_errors},
};

/// Returns the errors of the strong rules in the tests, the `case`
/// commands, and the redirects of a program.
pub fn check(file: &str, found: &Found<'_>, numbers: &BTreeSet<&str>) -> Vec<Diagnostic> {
    let tests = found
        .tests
        .iter()
        .flat_map(|test| test_errors(file, &test.expr, numbers));
    let cases = found
        .cases
        .iter()
        .flat_map(|clause| case_errors(file, clause, numbers));
    let redirects = found
        .redirects
        .iter()
        .flat_map(|redirect| redirect_errors(file, redirect, numbers));
    tests.chain(cases).chain(redirects).collect()
}

/// Bash does not split the words of a test. The right side of `==`, `=`,
/// and `!=` is a pattern, so an unquoted expansion there matches as a
/// pattern.
fn test_errors(
    file: &str,
    expression: &ExtendedTestExpr,
    numbers: &BTreeSet<&str>,
) -> Vec<Diagnostic> {
    match expression {
        ExtendedTestExpr::And(left, right) | ExtendedTestExpr::Or(left, right) => {
            let mut errors = test_errors(file, left, numbers);
            errors.extend(test_errors(file, right, numbers));
            errors
        }
        ExtendedTestExpr::Not(inner) | ExtendedTestExpr::Parenthesized(inner) => {
            test_errors(file, inner, numbers)
        }
        ExtendedTestExpr::UnaryTest(_predicate, word) => indirect_errors(file, word),
        ExtendedTestExpr::BinaryTest(predicate, left, right) => {
            let mut errors = indirect_errors(file, left);
            errors.extend(indirect_errors(file, right));
            if matches!(
                predicate,
                BinaryPredicate::StringExactlyMatchesPattern
                    | BinaryPredicate::StringDoesNotExactlyMatchPattern
            ) {
                errors.extend(pattern_errors(file, right, numbers));
            }
            errors
        }
    }
}

/// Bash does not split the word of a `case`, but each pattern matches as a
/// pattern.
fn case_errors(
    file: &str,
    clause: &CaseClauseCommand,
    numbers: &BTreeSet<&str>,
) -> Vec<Diagnostic> {
    let mut errors = indirect_errors(file, &clause.value);
    for pattern in clause.cases.iter().flat_map(|item| item.patterns.iter()) {
        errors.extend(indirect_errors(file, pattern));
        errors.extend(pattern_errors(file, pattern, numbers));
    }
    errors
}

/// Bash splits the target of a file redirect. It does not split a
/// here-string.
fn redirect_errors(file: &str, redirect: &IoRedirect, numbers: &BTreeSet<&str>) -> Vec<Diagnostic> {
    match redirect {
        IoRedirect::File(
            _,
            _,
            IoFileRedirectTarget::Filename(word) | IoFileRedirectTarget::Duplicate(word),
        )
        | IoRedirect::OutputAndError(word, _) => {
            let mut errors = split_errors(file, word, numbers);
            errors.extend(indirect_errors(file, word));
            errors
        }
        IoRedirect::HereString(_fd, word) => indirect_errors(file, word),
        IoRedirect::File(
            _,
            _,
            IoFileRedirectTarget::Fd(_) | IoFileRedirectTarget::ProcessSubstitution(..),
        )
        | IoRedirect::HereDocument(..) => Vec::new(),
    }
}

fn pattern_errors(file: &str, word: &Word, numbers: &BTreeSet<&str>) -> Vec<Diagnostic> {
    expansions::splitting(&word.value, numbers)
        .into_iter()
        .filter_map(|text| {
            let message = format!("`{text}` is a pattern here; put it in double quotes");
            at_word(file, word, message)
        })
        .collect()
}
