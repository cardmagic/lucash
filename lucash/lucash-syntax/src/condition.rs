//! Conditions: `if (expression) {`, `} else if (expression) {`, `} else {`,
//! and `while (expression) {`, each on its own line, or a whole `if` or
//! `while` on one line. Each condition becomes a call of the
//! `__lucash_condition` builtin, which evaluates the expression. A line
//! without `) {` after its condition stays bash, so `if (cd /tmp && ls);
//! then` keeps its meaning.

use crate::{
    blocks::Closing, condition_chain, declaration::single_quoted, tokens, translated::Translated,
};

/// A condition: the text of its expression, and the byte offset of that
/// text in its line.
#[derive(Clone, Copy)]
pub struct Condition<'source> {
    expression: &'source str,
    offset: usize,
}

impl Condition<'_> {
    /// Returns the call of the builtin that evaluates the condition.
    pub fn call(&self) -> String {
        format!(
            "__lucash_condition {} \"${{BASH_SOURCE[0]:-$0}}\" \"$LINENO\"",
            single_quoted(self.expression)
        )
    }

    fn site(&self, line: &str, number: usize) -> ConditionSite {
        let before = line.get(..self.offset).unwrap_or_default();
        ConditionSite {
            line: number,
            column: before.chars().count() + 1,
            expression: self.expression.to_owned(),
        }
    }
}

/// A condition in a source file.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ConditionSite {
    /// The line of the condition, from 1.
    pub line: usize,
    /// The column of the first character of the expression, from 1.
    pub column: usize,
    /// The text of the expression.
    pub expression: String,
}

/// The kind of a condition line.
#[derive(Clone, Copy)]
enum Kind<'source> {
    If(Condition<'source>),
    ElseIf(Condition<'source>),
    Else,
    While(Condition<'source>),
}

/// A line that opens or continues a condition.
pub struct ConditionLine<'source> {
    line: &'source str,
    indent: &'source str,
    kind: Kind<'source>,
    rest: &'source str,
}

impl ConditionLine<'_> {
    /// Returns the bash text of the line, or `None` for a form that lucash
    /// does not translate. Then the line stays bash.
    pub fn translate(&self) -> Option<Translated> {
        if tokens::ends_with_brace(self.rest) {
            return self.one_line().map(Translated::from);
        }
        let indent = self.indent;
        let (opening, closing) = match self.kind {
            Kind::If(condition) => (
                format!("{indent}if {}; then", condition.call()),
                Closing::Branch,
            ),
            Kind::ElseIf(condition) => (
                format!("{indent}}} elif {}; then", condition.call()),
                Closing::Branch,
            ),
            Kind::Else => (format!("{indent}}} else"), Closing::Else),
            Kind::While(condition) => (
                format!("{indent}while {}; do", condition.call()),
                Closing::Done,
            ),
        };
        Some(Translated::block(&opening, self.rest.trim_end(), closing))
    }

    /// Returns the bash text of a whole `if` or `while` on one line.
    fn one_line(&self) -> Option<String> {
        let bash = match self.kind {
            Kind::If(condition) => condition_chain::if_bash(&condition_chain::branches(
                self.line, condition, self.rest,
            )?),
            Kind::While(condition) => condition_chain::while_bash(condition, self.rest)?,
            Kind::ElseIf(_) | Kind::Else => return None,
        };
        Some(format!("{}{bash}", self.indent))
    }

    /// Returns each condition that the translation of the line evaluates.
    fn conditions(&self) -> Vec<Condition<'_>> {
        if self.translate().is_none() {
            return Vec::new();
        }
        match self.kind {
            Kind::If(condition) if tokens::ends_with_brace(self.rest) => {
                condition_chain::branches(self.line, condition, self.rest)
                    .map(|branches| condition_chain::conditions(&branches))
                    .unwrap_or_default()
            }
            Kind::If(condition) | Kind::ElseIf(condition) | Kind::While(condition) => {
                vec![condition]
            }
            Kind::Else => Vec::new(),
        }
    }
}

/// Returns each condition that lucash translates in a program, in source
/// order.
pub fn conditions(source: &str) -> Vec<ConditionSite> {
    let quoted = crate::quoted_lines::inside_words(source);
    source
        .lines()
        .zip(1..)
        .filter(|(_, number)| !quoted.contains(&(number - 1)))
        .flat_map(|(text, number)| {
            parse(text).map_or_else(Vec::new, |line| {
                line.conditions()
                    .iter()
                    .map(|condition| condition.site(text, number))
                    .collect()
            })
        })
        .collect()
}

/// Parses a line that opens or continues a condition.
pub fn parse(line: &str) -> Option<ConditionLine<'_>> {
    let text = line.trim_start();
    let indent = line.strip_suffix(text)?;
    let (kind, rest) = kind(line, text)?;
    Some(ConditionLine {
        line,
        indent,
        kind,
        rest,
    })
}

/// Returns the kind of a condition line and the text after its `{`.
fn kind<'source>(line: &'source str, text: &'source str) -> Option<(Kind<'source>, &'source str)> {
    if let Some(after) = word(text, "if") {
        let (condition, rest) = split(line, after)?;
        return Some((Kind::If(condition), rest));
    }
    if let Some(after) = word(text, "while") {
        let (condition, rest) = split(line, after)?;
        return Some((Kind::While(condition), rest));
    }
    let after_else = word(text.strip_prefix('}')?.trim_start(), "else")?;
    if let Some(after_if) = word(after_else, "if") {
        let (condition, rest) = split(line, after_if)?;
        return Some((Kind::ElseIf(condition), rest));
    }
    Some((Kind::Else, opening_brace(after_else)?))
}

/// Returns the text after a keyword and the spaces after it. A space, `(`,
/// or `{` must come after the keyword.
pub fn word<'text>(text: &'text str, keyword: &str) -> Option<&'text str> {
    let rest = text.strip_prefix(keyword)?;
    rest.starts_with(|character: char| character.is_whitespace() || "({".contains(character))
        .then(|| rest.trim_start())
}

/// Returns the text after a `{` that opens a block: the `{` comes first,
/// and the end of the line or a space comes after it.
pub fn opening_brace(text: &str) -> Option<&str> {
    let rest = text.strip_prefix('{')?;
    (rest.is_empty() || rest.starts_with(char::is_whitespace)).then(|| rest.trim_start())
}

/// Splits `(expression) { rest` at the `)` that ends the expression. A `{`
/// comes after that `)`. It is the first such `)` that gives a valid
/// expression, else the first such `)`. `text` is the end of `line`.
pub fn split<'source>(
    line: &'source str,
    text: &'source str,
) -> Option<(Condition<'source>, &'source str)> {
    let inner = text.strip_prefix('(')?;
    let start = line.len().checked_sub(inner.len())?;
    let candidates: Vec<(&str, &str)> = inner
        .match_indices(')')
        .filter_map(|(index, _)| {
            let rest = opening_brace(inner.get(index + 1..)?.trim_start())?;
            Some((inner.get(..index)?, rest))
        })
        .collect();
    let (expression, rest) = candidates
        .iter()
        .find(|(expression, _)| crate::expression::parse(expression).is_ok())
        .or_else(|| candidates.first())
        .copied()?;
    let leading = expression.len() - expression.trim_start().len();
    let condition = Condition {
        expression: expression.trim(),
        offset: start + leading,
    };
    Some((condition, rest))
}
