//! Checks the condition of each `if`, `else if`, and `while`: each
//! condition must be an expression. A condition reads names the same way
//! as the value of a `const` or `var`.

use lucash_syntax::{conditions, expression};

use crate::{Diagnostic, contract_names::free_names};

/// Returns an error for each condition that is not an expression, at the
/// first character of the condition.
pub fn check(file: &str, source: &str) -> Vec<Diagnostic> {
    conditions(source)
        .into_iter()
        .filter_map(|site| {
            let error = expression::parse(&site.expression).err()?;
            let message = format!("cannot read the condition: {error}");
            Some(Diagnostic::at(file, site.line, site.column, message).in_source())
        })
        .collect()
}

/// Returns each name that a condition reads, with the line and the column
/// of the condition.
pub fn reads(source: &str) -> Vec<(String, usize, usize)> {
    conditions(source)
        .into_iter()
        .flat_map(|site| {
            let names = expression::parse(&site.expression)
                .map(|parsed| free_names(&parsed, &[]))
                .unwrap_or_default();
            names
                .into_iter()
                .map(move |name| (name, site.line, site.column))
        })
        .collect()
}
