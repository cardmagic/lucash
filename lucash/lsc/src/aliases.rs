//! The type aliases that a script sees: its own `type` lines, and the
//! exported aliases of the modules that it imports.

use std::collections::BTreeMap;

use brush_parser::ast::SimpleCommand;
use lucash_syntax::{
    type_alias::{AliasLine, aliases},
    types::{self, BUILT_IN_NAMES, Type},
};

use crate::{Diagnostic, Script, calls::Found, modules::imports};

/// The commands that run a file in the current scope, so its aliases are
/// unknown to lsc.
const SOURCE_COMMANDS: [&str; 2] = ["source", "."];

/// The aliases of a script.
#[derive(Default)]
pub struct Aliases {
    table: BTreeMap<String, Type>,
    open: bool,
}

/// Why the text of a type does not give a type.
pub struct Problem {
    /// The error message.
    pub message: String,
    /// The alias name that does not exist, if that is the problem.
    pub name: Option<String>,
}

impl Aliases {
    /// Returns the type of the text, with each alias resolved.
    pub fn resolve(&self, text: &str) -> Result<Type, Problem> {
        let parsed = types::parse(text).map_err(|error| Problem {
            message: error.to_string(),
            name: None,
        })?;
        if let Some(unknown) = parsed
            .alias_names()
            .into_iter()
            .find(|name| !self.table.contains_key(*name))
        {
            return Err(Problem {
                message: format!("unknown type `{unknown}`"),
                name: Some(unknown.to_owned()),
            });
        }
        types::resolve(&parsed, &|name| self.table.get(name).cloned()).map_err(|message| Problem {
            message,
            name: None,
        })
    }

    /// Returns the type of the text, or `None` if it does not resolve.
    pub fn type_of(&self, text: &str) -> Option<Type> {
        self.resolve(text).ok()
    }

    /// Returns the canonical text of the type of the text, or the text
    /// itself if it does not resolve.
    pub fn canonical(&self, text: &str) -> String {
        self.type_of(text)
            .map_or_else(|| text.to_owned(), |resolved| resolved.to_string())
    }

    /// Returns `true` if the script sources other files, which can declare
    /// aliases that lsc does not see.
    pub const fn is_open(&self) -> bool {
        self.open
    }

    /// Resolves an alias line and adds it. Returns the problem of the line.
    fn add(&mut self, alias: &AliasLine) -> Result<(), Problem> {
        if BUILT_IN_NAMES.contains(&alias.name.as_str()) {
            return Err(Problem {
                message: format!(
                    "`{}` is a built-in type, so it cannot be the name of an alias",
                    alias.name
                ),
                name: Some(alias.name.clone()),
            });
        }
        let resolved = self.resolve(&alias.type_text)?;
        self.table.insert(alias.name.clone(), resolved);
        Ok(())
    }
}

/// Returns the aliases of a script, and an error for each alias line that
/// does not resolve. The aliases of the imports come first.
pub fn collect(script: &Script<'_>, found: &Found<'_>) -> (Aliases, Vec<Diagnostic>) {
    let mut collected = Aliases {
        table: imported(script, found),
        open: found.commands.iter().any(|command| runs_source(command)),
    };
    let errors = aliases(script.source)
        .iter()
        .filter_map(|alias| {
            let problem = collected.add(alias).err()?;
            Some(problem_at(script, alias.line, None, &problem))
        })
        .collect();
    (collected, errors)
}

fn runs_source(command: &SimpleCommand) -> bool {
    command
        .word_or_name
        .as_ref()
        .is_some_and(|name| SOURCE_COMMANDS.contains(&name.value.as_str()))
}

/// Returns the exported aliases that the imports of a script bind, by the
/// names that the script uses for them.
fn imported(script: &Script<'_>, found: &Found<'_>) -> BTreeMap<String, Type> {
    let mut table = BTreeMap::new();
    for import in imports(found) {
        let module = import.module_text(script);
        let (own, exported) = own_aliases(&module);
        for (name, local) in import.names(&exported) {
            let aliased = exported
                .contains(&name)
                .then(|| own.table.get(&name))
                .flatten();
            if let Some(aliased) = aliased {
                table.insert(local, aliased.clone());
            }
        }
    }
    table
}

/// Returns the aliases of a source without its imports, and the names of
/// its exported aliases. An alias line that does not resolve adds nothing.
pub fn own_aliases(source: &str) -> (Aliases, Vec<String>) {
    let mut own = Aliases::default();
    let lines = aliases(source);
    for alias in &lines {
        let _ignored = own.add(alias);
    }
    let exported = lines
        .into_iter()
        .filter(|alias| alias.exported)
        .map(|alias| alias.name)
        .collect();
    (own, exported)
}

/// Returns the error of a problem on a line. The column is the place of
/// the alias name in the line, else `column`, else 1.
pub fn problem_at(
    script: &Script<'_>,
    line: usize,
    column: Option<usize>,
    problem: &Problem,
) -> Diagnostic {
    let text = script
        .source
        .lines()
        .nth(line.saturating_sub(1))
        .unwrap_or_default();
    let found = problem
        .name
        .as_deref()
        .and_then(|name| word_column(text, name));
    let column = found.or(column).unwrap_or(1);
    Diagnostic::at(script.name, line, column, problem.message.clone())
}

/// Returns the column of the first place where `name` is a whole word.
fn word_column(text: &str, name: &str) -> Option<usize> {
    let is_word =
        |character: char| character == '_' || character == '.' || character.is_ascii_alphanumeric();
    text.match_indices(name)
        .find(|(index, _match)| {
            let before = text.get(..*index).and_then(|head| head.chars().next_back());
            let after = text
                .get(index + name.len()..)
                .and_then(|tail| tail.chars().next());
            !before.is_some_and(is_word) && !after.is_some_and(is_word)
        })
        .map(|(index, _match)| index + 1)
}
