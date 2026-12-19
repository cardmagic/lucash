//! The one-line forms of a condition: `if (a) { x } else if (b) { y } else
//! { z }` and `while (a) { x }`. A branch ends at the first word `}` before
//! the word `else`, or at the word `}` at the end of the line.

use crate::{
    condition::{Condition, opening_brace, split, word},
    tokens,
};

/// A branch of a one-line `if`: its condition, or `None` for `else`, and
/// its body.
pub struct Branch<'source> {
    condition: Option<Condition<'source>>,
    body: &'source str,
}

/// Returns the branches of a one-line `if`. `rest` is the text after the
/// `{` of the first branch, and the end of `line`. Returns `None` if the
/// line does not end the `if`.
pub fn branches<'source>(
    line: &'source str,
    condition: Condition<'source>,
    rest: &'source str,
) -> Option<Vec<Branch<'source>>> {
    let (body, after) = body_and_after(rest)?;
    let mut branches = vec![Branch {
        condition: Some(condition),
        body,
    }];
    branches.extend(later_branches(line, after.trim_start())?);
    Some(branches)
}

/// Returns the branches after the `}` of a branch: none at the end of the
/// line, else an `else if` and its branches, or one `else`.
fn later_branches<'source>(line: &'source str, text: &'source str) -> Option<Vec<Branch<'source>>> {
    if text.trim_end().is_empty() {
        return Some(Vec::new());
    }
    let after_else = word(text, "else")?;
    if let Some(after_if) = word(after_else, "if") {
        let (condition, rest) = split(line, after_if)?;
        return branches(line, condition, rest);
    }
    let (body, after) = body_and_after(opening_brace(after_else)?)?;
    after.trim().is_empty().then(|| {
        vec![Branch {
            condition: None,
            body,
        }]
    })
}

/// Splits the text after the `{` of a branch at the `}` that ends it.
fn body_and_after(text: &str) -> Option<(&str, &str)> {
    let end = tokens::branch_end(text)?;
    Some((text.get(..end)?.trim(), text.get(end + 1..)?))
}

/// Returns the condition of each branch that has one.
pub fn conditions<'source>(branches: &[Branch<'source>]) -> Vec<Condition<'source>> {
    branches
        .iter()
        .filter_map(|branch| branch.condition)
        .collect()
}

/// Returns the bash text of a one-line `if`.
pub fn if_bash(branches: &[Branch<'_>]) -> String {
    let parts: Vec<String> = branches
        .iter()
        .zip(0..)
        .map(|(branch, index)| {
            let head = match (branch.condition, index) {
                (Some(condition), 0) => format!("if {}; then", condition.call()),
                (Some(condition), _) => format!("elif {}; then", condition.call()),
                (None, _) => String::from("else"),
            };
            format!("{head} {}", tokens::terminated(branch.body))
        })
        .collect();
    format!("{} fi", parts.join(" "))
}

/// Returns the bash text of a one-line `while`, or `None` if text follows
/// the `}` of its body.
pub fn while_bash(condition: Condition<'_>, rest: &str) -> Option<String> {
    let (body, after) = body_and_after(rest)?;
    after.trim().is_empty().then(|| {
        format!(
            "while {}; do {} done",
            condition.call(),
            tokens::terminated(body)
        )
    })
}
