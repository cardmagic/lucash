//! The places where lsc reads an expression: the value of each `const` and
//! `var`, each condition, and each contract clause. Each place sees only
//! the names whose types lsc knows for certain there.

use lucash_syntax::{
    conditions,
    contract::{ClauseKind, Contract, contracts},
    expression::{self, Expression},
    types::Type,
};

use super::first_missing;
use crate::{
    Diagnostic, Script,
    aliases::Aliases,
    calls::Found,
    expression_types::{Declaration, Names, type_of},
    inference::TypeContext,
    narrowing::{Region, narrowed_names},
};

/// Returns an error for each member that a value does not have, at the
/// name of the member: in the value of each `const` and `var`, in each
/// condition, and in each contract clause.
pub fn errors(
    script: &Script<'_>,
    found: &Found<'_>,
    context: &TypeContext,
    regions: &[Region],
) -> Vec<Diagnostic> {
    let lines: Vec<&str> = script.source.lines().collect();
    let mut known = Known {
        steps: Vec::new(),
        context,
        regions,
    };
    let mut diagnostics = Vec::new();
    for command in &found.commands {
        let Some(declaration) = Declaration::of(command) else {
            continue;
        };
        let names = known.names_at(declaration.line);
        let parsed = expression::parse(&declaration.expression).ok();
        let site = Site {
            line: declaration.line,
            column: expression_column(&lines, &declaration),
            text: &declaration.expression,
        };
        diagnostics.extend(
            parsed
                .as_ref()
                .and_then(|parsed| site.error(script.name, parsed, &names)),
        );
        known.add(&declaration, parsed.as_ref(), &names);
    }
    diagnostics.extend(condition_errors(script, &known));
    diagnostics.extend(
        contracts(script.source)
            .iter()
            .filter(|contract| contract.translates())
            .flat_map(|contract| contract_errors(script.name, contract, &context.aliases)),
    );
    diagnostics
}

/// A change to the names that lsc knows: the type of a name from its
/// declaration, or `None` if lsc does not know it for certain.
struct Step {
    line: usize,
    name: String,
    found: Option<Type>,
}

/// The names that lsc knows for certain, in the order of their
/// declarations.
struct Known<'context> {
    steps: Vec<Step>,
    context: &'context TypeContext,
    regions: &'context [Region],
}

impl Known<'_> {
    /// Returns the names that the declarations before the line give, with
    /// the narrowing of the branch that holds the line.
    fn names_at(&self, line: usize) -> Names {
        let mut names = Names::new();
        for step in self.steps.iter().filter(|step| step.line < line) {
            match &step.found {
                Some(found) => names.insert(step.name.clone(), found.clone()),
                None => names.remove(&step.name),
            };
        }
        narrowed_names(&names, self.regions, line)
    }

    fn add(&mut self, declaration: &Declaration<'_>, parsed: Option<&Expression>, names: &Names) {
        let found = self.certain_type(declaration, parsed, names);
        self.steps.push(Step {
            line: declaration.line,
            name: declaration.name.to_owned(),
            found,
        });
    }

    /// Returns the type of a declared name, if lsc knows it for certain:
    /// a declared type, or the type of the value of a `const` without a
    /// type. Bash can give a `var` without a type a value of another type,
    /// and a name with more than one declaration can be another variable
    /// in a function.
    fn certain_type(
        &self,
        declaration: &Declaration<'_>,
        parsed: Option<&Expression>,
        names: &Names,
    ) -> Option<Type> {
        if self.context.names.is_repeated(declaration.name) {
            return None;
        }
        if !declaration.type_text.is_empty() {
            return self.context.aliases.type_of(&declaration.type_text);
        }
        (declaration.kind == "const")
            .then(|| type_of(parsed?, names))
            .flatten()
    }
}

/// An expression in the source: its line, the column of its first
/// character, and its text.
struct Site<'text> {
    line: usize,
    column: usize,
    text: &'text str,
}

impl Site<'_> {
    /// Returns the error for the first member that its value does not
    /// have, at the name of the member.
    fn error(&self, file: &str, parsed: &Expression, names: &Names) -> Option<Diagnostic> {
        let missing = first_missing(parsed, names)?;
        let column = self.column + key_offset(self.text, &missing.key).unwrap_or_default();
        Some(Diagnostic::at(file, self.line, column, missing.message).in_source())
    }
}

fn condition_errors(script: &Script<'_>, known: &Known<'_>) -> Vec<Diagnostic> {
    conditions(script.source)
        .into_iter()
        .filter_map(|condition| {
            let parsed = expression::parse(&condition.expression).ok()?;
            let site = Site {
                line: condition.line,
                column: condition.column,
                text: &condition.expression,
            };
            site.error(script.name, &parsed, &known.names_at(condition.line))
        })
        .collect()
}

/// Returns the errors in the clauses of a contract. A clause sees the
/// parameters, and an `ensures` clause also sees `status` and `result`.
fn contract_errors(file: &str, contract: &Contract, aliases: &Aliases) -> Vec<Diagnostic> {
    let parameters: Names = contract
        .parameters
        .iter()
        .filter_map(|parameter| {
            Some((
                parameter.name.clone(),
                aliases.type_of(&parameter.type_name)?,
            ))
        })
        .collect();
    let result = (!contract.return_type.is_empty())
        .then(|| aliases.type_of(&contract.return_type))
        .flatten();
    let mut outcome = parameters.clone();
    outcome.insert(String::from("status"), Type::Number);
    outcome.remove("result");
    outcome.extend(result.map(|found| (String::from("result"), found)));
    contract
        .clauses
        .iter()
        .filter_map(|clause| {
            let parsed = expression::parse(&clause.expression).ok()?;
            let names = match clause.kind {
                ClauseKind::Requires => &parameters,
                ClauseKind::Ensures => &outcome,
            };
            let site = Site {
                line: clause.line,
                column: clause.column,
                text: &clause.expression,
            };
            site.error(file, &parsed, names)
        })
        .collect()
}

/// Returns the column of the value of a declaration in its source line,
/// or 1 if the line does not hold it.
fn expression_column(lines: &[&str], declaration: &Declaration<'_>) -> usize {
    let line = declaration
        .line
        .checked_sub(1)
        .and_then(|index| lines.get(index))
        .copied()
        .unwrap_or_default();
    line.rfind(declaration.expression.as_str())
        .and_then(|offset| line.get(..offset))
        .map_or(1, |before| before.chars().count() + 1)
}

/// Returns the offset in characters of the first `.key` in the text, after
/// its `.`. The key must end where a name ends.
fn key_offset(text: &str, key: &str) -> Option<usize> {
    let needle = format!(".{key}");
    let (index, _found) = text.match_indices(&needle).find(|(index, _found)| {
        let after = text
            .get(index + needle.len()..)
            .and_then(|rest| rest.chars().next());
        !after.is_some_and(|character| character.is_alphanumeric() || character == '_')
    })?;
    text.get(..=index).map(|before| before.chars().count())
}
