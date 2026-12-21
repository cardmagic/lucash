//! The bash text of a function with a contract.
//!
//! - The signature line opens the function and binds the parameters.
//! - Each `requires` line calls `__lucash_require`, which checks the clause
//!   before the body runs.
//! - Each `ensures` line is empty. If the function has an `ensures` clause,
//!   the `{` line defines a second function that holds the body, and the
//!   `}` of the body gets a call of that function and of `__lucash_ensure`.
//!   The second function binds the parameters again, so a change in the
//!   body does not reach the clauses.

use std::collections::BTreeMap;

use crate::{
    Translated,
    blocks::Closing,
    contract::{self, BODY_PREFIX, Clause, ClauseKind, Contract, Opening},
    declaration::single_quoted,
    module,
    signature::Signature,
};

const DEFINITION_FILE: &str = "\"${BASH_SOURCE[0]:-$0}\"";
const CALL: &str = "\"${BASH_SOURCE[1]:-$0}\" \"${BASH_LINENO[0]}\"";

/// Returns the bash text of each line of each function with a contract, by
/// the index of the line from 0.
pub fn roles(source: &str) -> BTreeMap<usize, Translated> {
    let lines = contract::lines(source);
    contract::contracts(source)
        .iter()
        .filter(|contract| contract.translates())
        .flat_map(|contract| function_lines(contract, &lines))
        .collect()
}

/// The words that each check of one function passes to its builtin.
struct Words {
    name: String,
    parameters: String,
}

fn function_lines(contract: &Contract, lines: &[&str]) -> Vec<(usize, Translated)> {
    let head_index = contract.line.saturating_sub(1);
    let Some(head_text) = lines.get(head_index) else {
        return Vec::new();
    };
    let Some(signature) = contract::head(head_text) else {
        return Vec::new();
    };
    let words = Words {
        name: contract.name.clone(),
        parameters: signature
            .parameter_words()
            .iter()
            .fold(String::new(), |mut text, word| {
                text.push(' ');
                text.push_str(&single_quoted(word));
                text
            }),
    };
    let mut bash = vec![(head_index, head_line(head_text, &signature).into())];
    bash.extend(contract.clauses.iter().map(|clause| {
        let indent = indent_of(lines, clause.line);
        (
            clause.line.saturating_sub(1),
            clause_line(indent, clause, &words).into(),
        )
    }));
    if let Opening::Line(line) = contract.opening {
        let indent = indent_of(lines, line);
        let opening = open_line(indent, contract, &signature, &words);
        bash.push((line.saturating_sub(1), opening));
    }
    bash
}

fn indent_of<'line>(lines: &[&'line str], line: usize) -> &'line str {
    let text = lines
        .get(line.saturating_sub(1))
        .copied()
        .unwrap_or_default();
    text.get(..text.len() - text.trim_start().len())
        .unwrap_or_default()
}

fn head_line(text: &str, signature: &Signature<'_>) -> String {
    module::exported(text).map_or_else(
        || signature.to_bash(),
        |(indent, _form)| {
            format!(
                "{indent}__lucash_export {}; {}",
                signature.name(),
                signature.to_bash()
            )
        },
    )
}

fn clause_line(indent: &str, clause: &Clause, words: &Words) -> String {
    match clause.kind {
        ClauseKind::Ensures => String::new(),
        ClauseKind::Requires => format!(
            "{indent}__lucash_require {} {} {} {DEFINITION_FILE} {CALL}{} || return 2",
            words.name,
            clause.line,
            single_quoted(&clause.expression),
            words.parameters
        ),
    }
}

fn open_line(
    indent: &str,
    contract: &Contract,
    signature: &Signature<'_>,
    words: &Words,
) -> Translated {
    if !contract.has_ensures() {
        return String::new().into();
    }
    let opening = format!("{indent}function {BODY_PREFIX}{}", words.name);
    let bindings = signature.bindings();
    let bash = if bindings.is_empty() {
        format!("{opening} {{")
    } else {
        format!("{opening} {{ {bindings}")
    };
    let closing = Closing::Epilogue(epilogue(contract, words));
    Translated {
        bash,
        block: Some((opening.len() + 1, closing)),
    }
}

/// Returns the text after the `}` of the body: the call of the body, then
/// the check of the `ensures` clauses, then the `}` of the function.
fn epilogue(contract: &Contract, words: &Words) -> String {
    let clauses = contract
        .clauses
        .iter()
        .filter(|clause| clause.kind == ClauseKind::Ensures)
        .fold(String::new(), |mut text, clause| {
            text.push(' ');
            text.push_str(&clause.line.to_string());
            text.push(' ');
            text.push_str(&single_quoted(&clause.expression));
            text
        });
    let capture = if contract.captures_output() {
        "--capture "
    } else {
        ""
    };
    format!(
        "; __lucash_run_body {capture}{BODY_PREFIX}{name} \"$@\"; __lucash_ensure {name} {} {DEFINITION_FILE}{} --{clauses}; }}",
        single_quoted(&contract.return_type),
        words.parameters,
        name = words.name,
    )
}
