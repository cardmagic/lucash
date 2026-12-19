//! Contracts: `requires` and `ensures` clauses on the lines between a typed
//! signature and the `{` of its body.

use crate::{
    module,
    signature::{self, Signature},
};

/// The prefix of the name of the second function that runs the body of a
/// function with an `ensures` clause.
pub const BODY_PREFIX: &str = "__lucash_body_";

/// The kind of a contract clause.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ClauseKind {
    /// `requires`: a condition that each call must meet.
    Requires,
    /// `ensures`: a condition that the function must meet when it returns.
    Ensures,
}

impl ClauseKind {
    /// Returns the word that starts the clause.
    pub const fn word(self) -> &'static str {
        match self {
            Self::Requires => "requires",
            Self::Ensures => "ensures",
        }
    }
}

/// One clause of a contract.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Clause {
    /// The kind of the clause.
    pub kind: ClauseKind,
    /// The text of the expression after the word.
    pub expression: String,
    /// The line number of the clause, from 1.
    pub line: usize,
    /// The column of the expression, from 1.
    pub column: usize,
}

/// A parameter of a function with a contract.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ContractParameter {
    /// The name of the parameter.
    pub name: String,
    /// The type of the parameter, as text.
    pub type_name: String,
    /// `true` for a rest parameter, which binds the remaining arguments.
    pub rest: bool,
    /// The text of the default value, if the parameter has one.
    pub default: Option<String>,
}

/// Where the body of a function with a contract opens.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Opening {
    /// A line with only `{`, at this line number.
    Line(usize),
    /// The text ends before the `{`, for example in input that is not
    /// complete yet.
    EndOfText,
    /// A line that is not a clause and not `{`, at this line number. The
    /// signature and its clauses stay bash.
    Missing(usize),
}

/// A typed signature whose `{` is on a later line, with the clauses before
/// that `{`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Contract {
    /// The name of the function.
    pub name: String,
    /// The parameters of the function.
    pub parameters: Vec<ContractParameter>,
    /// The return type without its `:`, or empty text.
    pub return_type: String,
    /// The clauses, in source order.
    pub clauses: Vec<Clause>,
    /// The line number of the signature, from 1.
    pub line: usize,
    /// Where the body opens.
    pub opening: Opening,
}

impl Contract {
    /// Returns `true` if lucash translates the function: its body opens on a
    /// later line, or the text ends first.
    pub const fn translates(&self) -> bool {
        !matches!(self.opening, Opening::Missing(_))
    }

    /// Returns `true` if an `ensures` clause uses `result` and the return
    /// type is a value, not `boolean`. Then the output of the body is the
    /// result, so the runtime keeps a copy of it.
    pub fn captures_output(&self) -> bool {
        let has_value_type = !self.return_type.is_empty() && self.return_type != "boolean";
        has_value_type
            && self.clauses.iter().any(|clause| {
                clause.kind == ClauseKind::Ensures
                    && clause
                        .expression
                        .split(|character: char| {
                            character != '_' && !character.is_ascii_alphanumeric()
                        })
                        .any(|word| word == "result")
            })
    }

    /// Returns `true` if the function has an `ensures` clause.
    pub fn has_ensures(&self) -> bool {
        self.clauses
            .iter()
            .any(|clause| clause.kind == ClauseKind::Ensures)
    }
}

/// Returns each typed signature in a lucash program whose `{` is not on its
/// line, also after `export`.
pub fn contracts(source: &str) -> Vec<Contract> {
    let lines = lines(source);
    let mut found = Vec::new();
    let mut index = 0;
    while let Some(line) = lines.get(index) {
        index += 1;
        let Some(signature) = head(line) else {
            continue;
        };
        let contract = scan(&signature, index, &lines);
        index = match contract.opening {
            Opening::Line(brace_line) => brace_line,
            Opening::EndOfText | Opening::Missing(_) => index,
        };
        found.push(contract);
    }
    found
}

/// Returns the lines of the text without their newlines, the same way the
/// translator reads them.
pub(crate) fn lines(source: &str) -> Vec<&str> {
    source
        .split_inclusive('\n')
        .map(|line| line.strip_suffix('\n').unwrap_or(line))
        .collect()
}

/// Returns the signature of a head line, also after `export`.
pub(crate) fn head(line: &str) -> Option<Signature<'_>> {
    let form = module::exported(line).map_or(line, |(_indent, form)| form);
    signature::parse_head(form)
}

/// Reads the clauses after the head, from the line at `start` (from 0).
fn scan(signature: &Signature<'_>, start: usize, lines: &[&str]) -> Contract {
    let mut clauses = Vec::new();
    let mut opening = Opening::EndOfText;
    for (index, text) in lines.iter().enumerate().skip(start) {
        let line = index + 1;
        if let Some(clause) = clause(text, line) {
            clauses.push(clause);
            continue;
        }
        let trimmed = text.trim();
        if trimmed.is_empty() || trimmed.starts_with('#') {
            continue;
        }
        opening = if trimmed == "{" {
            Opening::Line(line)
        } else {
            Opening::Missing(line)
        };
        break;
    }
    Contract {
        name: signature.name().to_owned(),
        parameters: signature.contract_parameters(),
        return_type: signature.return_type().to_owned(),
        clauses,
        line: start,
        opening,
    }
}

/// Parses a clause line: `requires expression` or `ensures expression`.
fn clause(text: &str, line: usize) -> Option<Clause> {
    let trimmed = text.trim_start();
    [ClauseKind::Requires, ClauseKind::Ensures]
        .into_iter()
        .find_map(|kind| {
            let rest = trimmed.strip_prefix(kind.word())?;
            let starts_with_space = rest.is_empty() || rest.starts_with(char::is_whitespace);
            let expression = rest.trim_start();
            let before = text
                .get(..text.len() - expression.len())
                .unwrap_or_default();
            starts_with_space.then(|| Clause {
                kind,
                expression: expression.trim_end().to_owned(),
                line,
                column: before.chars().count() + 1,
            })
        })
}
