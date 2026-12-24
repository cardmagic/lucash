//! The documentation of a module: each export with its comment.

use crate::{
    contract::{self, Clause, ClauseKind, Contract},
    declaration, module, quoted_lines, signature, type_alias,
};

/// The kind of an export.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DocKind {
    /// `export function`.
    Function,
    /// `export const`.
    Constant,
    /// `export var`.
    Variable,
    /// `export type`.
    Type,
}

/// One export of a module, as an API page shows it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DocItem {
    /// The exported name.
    pub name: String,
    /// The kind of the export.
    pub kind: DocKind,
    /// The line number of the export, from 1.
    pub line: usize,
    /// The comment directly above the export, without its `#` signs.
    pub comment: String,
    /// The parameters of a function.
    pub parameters: Vec<crate::ParameterRecord>,
    /// The return type of a function, or empty text without one.
    pub return_type: String,
    /// The type of a value or an alias, or empty text without one.
    pub type_text: String,
    /// The expression of each `requires` clause of a function.
    pub requires: Vec<String>,
    /// The expression of each `ensures` clause of a function.
    pub ensures: Vec<String>,
}

impl DocItem {
    fn new(name: &str, kind: DocKind, line: usize) -> Self {
        Self {
            name: name.to_owned(),
            kind,
            line,
            comment: String::new(),
            parameters: Vec::new(),
            return_type: String::new(),
            type_text: String::new(),
            requires: Vec::new(),
            ensures: Vec::new(),
        }
    }
}

/// The start of each comment that gives an instruction to a tool.
const DIRECTIVES: [&str; 4] = ["!", " typed:", " lsc-expect-error", " shellcheck "];

/// Returns the documentation of each export of a module, in source order.
///
/// The comment of an export is the `#` lines directly above it. A blank
/// line ends the comment. A shebang and the lines that give an instruction
/// to a tool, such as `# typed: strong`, are not part of it. A line in
/// quotes or in a heredoc is text, so it is not an export.
pub fn docs(source: &str) -> Vec<DocItem> {
    let lines: Vec<&str> = source.lines().collect();
    let contracts = contract::contracts(source);
    let text_lines = quoted_lines::inside_words(source);
    lines
        .iter()
        .enumerate()
        .filter(|(index, _text)| !text_lines.contains(index))
        .filter_map(|(index, text)| {
            let (_indent, form) = module::exported(text)?;
            let mut item = item(form, index + 1, &contracts)?;
            item.comment = comment_above(lines.get(..index)?);
            Some(item)
        })
        .collect()
}

fn item(form: &str, line: usize, contracts: &[Contract]) -> Option<DocItem> {
    let contract = contracts
        .iter()
        .find(|contract| contract.line == line && contract.translates());
    let signature = signature::parse(form)
        .or_else(|| contract.and_then(|_contract| signature::parse_head(form)));
    if let Some(signature) = signature {
        let clauses = contract.map_or(&[][..], |contract| &contract.clauses);
        return Some(DocItem {
            parameters: signature.parameter_records(),
            return_type: signature.return_type().to_owned(),
            requires: expressions(clauses, ClauseKind::Requires),
            ensures: expressions(clauses, ClauseKind::Ensures),
            ..DocItem::new(signature.name(), DocKind::Function, line)
        });
    }
    if let Some(alias) = type_alias::parse(form) {
        return Some(DocItem {
            type_text: alias.type_text().to_owned(),
            ..DocItem::new(alias.name(), DocKind::Type, line)
        });
    }
    let declaration = declaration::parse(form)?;
    let kind = if form.starts_with("const ") {
        DocKind::Constant
    } else {
        DocKind::Variable
    };
    Some(DocItem {
        type_text: declaration.type_text().to_owned(),
        ..DocItem::new(declaration.name(), kind, line)
    })
}

fn expressions(clauses: &[Clause], kind: ClauseKind) -> Vec<String> {
    clauses
        .iter()
        .filter(|clause| clause.kind == kind)
        .map(|clause| clause.expression.clone())
        .collect()
}

/// Returns the text of the `#` lines at the end of the lines.
fn comment_above(lines: &[&str]) -> String {
    let mut comment: Vec<&str> = lines
        .iter()
        .rev()
        .map_while(|line| line.trim().strip_prefix('#'))
        .filter(|text| !DIRECTIVES.iter().any(|start| text.starts_with(start)))
        .map(|text| text.strip_prefix(' ').unwrap_or(text))
        .collect();
    comment.reverse();
    comment.join("\n").trim_matches('\n').to_owned()
}
