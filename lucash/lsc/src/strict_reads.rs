//! Two strict rules about reads:
//!
//! - A typed function uses its parameter names, not `$1` or `$@`.
//! - An environment variable gets a type where the file reads it first.

use std::collections::BTreeSet;

use brush_parser::ast::{CommandPrefixOrSuffixItem, SimpleCommand, Word};
use lucash_syntax::{TypedFunction, expression};

use crate::{
    Diagnostic,
    calls::{Found, walk_function},
    contract_names::free_names,
    expansions, generated, numbers,
    shell_variables::SHELL_VARIABLES,
    strict::{assigned_name, declared_names},
    strong::at_word,
    typed_names::{TypedName, is_typed_on, typed_names},
    words::all_words,
};

/// The commands that set the names of their arguments.
const READ_COMMANDS: [&str; 5] = ["read", "mapfile", "readarray", "printf", "getopts"];

/// Returns an error for each positional parameter in the body of a typed
/// function. The generated code of a signature or a contract is allowed.
pub fn positional_errors(
    file: &str,
    found: &Found<'_>,
    functions: &[TypedFunction],
) -> Vec<Diagnostic> {
    let bindings: Vec<&SimpleCommand> = numbers::parameter_bindings(found, functions)
        .into_iter()
        .map(|(binding, _types)| binding)
        .collect();
    let errors: BTreeSet<Diagnostic> = found
        .functions
        .iter()
        .filter(|definition| {
            generated::typed_function(functions, &definition.fname.value).is_some()
        })
        .flat_map(|definition| user_words(&walk_function(definition), &bindings))
        .flat_map(|word| {
            expansions::parameters(&word.value)
                .into_iter()
                .filter(|text| is_positional(text))
                .filter_map(move |text| {
                    let message =
                        format!("a typed function uses its parameter names, not `{text}`");
                    at_word(file, word, message)
                })
        })
        .collect();
    errors.into_iter().collect()
}

/// Returns the words of a function body without the generated commands.
fn user_words<'program>(
    body: &Found<'program>,
    bindings: &[&SimpleCommand],
) -> Vec<&'program Word> {
    let user = Found {
        commands: body
            .commands
            .iter()
            .copied()
            .filter(|command| !is_generated(command, bindings))
            .collect(),
        functions: Vec::new(),
        loops: body.loops.clone(),
        tests: body.tests.clone(),
        cases: body.cases.clone(),
        redirects: body.redirects.clone(),
    };
    all_words(&user)
}

fn is_generated(command: &SimpleCommand, bindings: &[&SimpleCommand]) -> bool {
    let generated_name = command
        .word_or_name
        .as_ref()
        .is_some_and(|name| name.value.starts_with("__lucash_"));
    generated_name
        || bindings
            .iter()
            .any(|binding| std::ptr::eq(*binding, command))
}

/// Returns `true` for `$1` to `$9`, `${N…}`, `$@`, and `$*`. `$0` and `$#`
/// are not positional parameters.
fn is_positional(text: &str) -> bool {
    let rest = text.strip_prefix('$').unwrap_or(text);
    let rest = rest.strip_prefix('{').unwrap_or(rest);
    rest.starts_with(|character: char| matches!(character, '1'..='9' | '@' | '*'))
}

/// One read of a name, and whether a typed declaration holds it.
struct Read {
    name: String,
    line: usize,
    column: usize,
    typed: bool,
}

/// Returns an error for each environment variable whose first read is not
/// in a typed declaration.
pub fn environment_errors(script: &crate::Script<'_>, found: &Found<'_>) -> Vec<Diagnostic> {
    let file = script.name;
    let declared = declared(found);
    let mut reads = bash_reads(found, &typed_names(found));
    reads.extend(lucash_reads(found));
    let conditions = crate::conditions::reads(script.source).into_iter();
    reads.extend(conditions.map(|(name, line, column)| Read {
        name,
        line,
        column,
        typed: false,
    }));
    reads.sort_by_key(|read| (read.line, read.column));
    let mut seen = BTreeSet::new();
    reads
        .into_iter()
        .filter(|read| is_environment_name(&read.name))
        .filter(|read| !declared.contains(read.name.as_str()) && !SHELL_VARIABLES.contains(&read.name.as_str()))
        .filter(|read| seen.insert(read.name.clone()))
        .filter(|read| !read.typed)
        .map(|read| {
            let message = format!(
                "`{name}` comes from the environment; give it a type where the file reads it first, as in `const {lower}: string = \"${name}\"`",
                name = read.name,
                lower = read.name.to_lowercase()
            );
            Diagnostic::at(file, read.line, read.column, message)
        })
        .collect()
}

/// Returns `true` for a name in the form of an environment variable:
/// uppercase letters, digits, and `_`. A lowercase name that the file does
/// not declare is a variable of a caller or of sourced code.
fn is_environment_name(name: &str) -> bool {
    name.chars().all(|character| {
        character == '_' || character.is_ascii_uppercase() || character.is_ascii_digit()
    })
}

/// Returns each name that the file declares or sets.
fn declared<'program>(found: &Found<'program>) -> BTreeSet<&'program str> {
    let mut names = declared_names(found);
    names.extend(
        found
            .loops
            .iter()
            .map(|clause| clause.variable_name.as_str()),
    );
    for command in &found.commands {
        names.extend(prefix_assignments(command));
        if command
            .word_or_name
            .as_ref()
            .is_some_and(|name| READ_COMMANDS.contains(&name.value.as_str()))
        {
            names.extend(crate::arguments(command).map(|word| word.value.as_str()));
        }
    }
    names
}

fn prefix_assignments(command: &SimpleCommand) -> impl Iterator<Item = &str> {
    command
        .prefix
        .iter()
        .flat_map(|prefix| prefix.0.iter())
        .filter_map(|item| match item {
            CommandPrefixOrSuffixItem::AssignmentWord(assignment, _word) => {
                Some(assigned_name(assignment))
            }
            CommandPrefixOrSuffixItem::Word(_)
            | CommandPrefixOrSuffixItem::IoRedirect(_)
            | CommandPrefixOrSuffixItem::ProcessSubstitution(..) => None,
        })
}

/// Returns each read of a name in the bash words. A read in the value of a
/// typed declaration command is typed.
fn bash_reads(found: &Found<'_>, typed: &[TypedName<'_>]) -> Vec<Read> {
    let mut reads: Vec<Read> = found
        .commands
        .iter()
        .filter(|command| !is_generated(command, &[]))
        .flat_map(|command| command_reads(command, typed))
        .collect();
    let others = Found {
        loops: found.loops.clone(),
        tests: found.tests.clone(),
        cases: found.cases.clone(),
        redirects: found.redirects.clone(),
        ..Found::default()
    };
    reads.extend(all_words(&others).into_iter().flat_map(word_reads));
    reads
}

fn command_reads(command: &SimpleCommand, typed: &[TypedName<'_>]) -> Vec<Read> {
    let prefix = command.prefix.iter().flat_map(|list| list.0.iter());
    let suffix = command.suffix.iter().flat_map(|list| list.0.iter());
    prefix
        .chain(suffix)
        .flat_map(|item| match item {
            CommandPrefixOrSuffixItem::AssignmentWord(assignment, word) => {
                let line = word.loc.as_ref().map_or(0, |span| span.start.line);
                let typed_here = is_typed_on(typed, assigned_name(assignment), line);
                word_reads(word)
                    .into_iter()
                    .map(|read| Read {
                        typed: typed_here,
                        ..read
                    })
                    .collect()
            }
            CommandPrefixOrSuffixItem::Word(word) => word_reads(word),
            CommandPrefixOrSuffixItem::IoRedirect(_)
            | CommandPrefixOrSuffixItem::ProcessSubstitution(..) => Vec::new(),
        })
        .collect()
}

fn word_reads(word: &Word) -> Vec<Read> {
    let Some(start) = word.loc.as_ref().map(|span| &span.start) else {
        return Vec::new();
    };
    expansions::parameters(&word.value)
        .iter()
        .filter_map(|text| named(text))
        .map(|name| Read {
            name: name.to_owned(),
            line: start.line,
            column: start.column,
            typed: false,
        })
        .collect()
}

/// Returns the name of a named parameter expansion, such as `NAME` in
/// `$NAME`, `${NAME:-x}`, `${#NAME}`, or `${NAME[0]}`.
fn named(text: &str) -> Option<&str> {
    let rest = text.strip_prefix('$')?;
    let rest = rest
        .strip_prefix('{')
        .map_or(rest, |inner| inner.trim_start_matches(['#', '!']));
    let end = rest
        .find(|character: char| character != '_' && !character.is_ascii_alphanumeric())
        .unwrap_or(rest.len());
    let name = rest.get(..end)?;
    name.starts_with(|character: char| character == '_' || character.is_ascii_alphabetic())
        .then_some(name)
}

/// Returns each read of a name in the expression of a `const` or `var`.
fn lucash_reads(found: &Found<'_>) -> Vec<Read> {
    found
        .commands
        .iter()
        .filter_map(|command| {
            let name = command.word_or_name.as_ref()?;
            (name.value == "__lucash_declare").then_some((name, command))
        })
        .flat_map(|(name, command)| {
            let mut words = crate::arguments(command).skip(2);
            let type_text = words
                .next()
                .map(|word| brush_parser::unquote_str(&word.value));
            let text = words
                .next()
                .map(|word| brush_parser::unquote_str(&word.value));
            let names = text
                .and_then(|text| expression::parse(&text).ok())
                .map(|parsed| free_names(&parsed, &[]))
                .unwrap_or_default();
            let start = name
                .loc
                .as_ref()
                .map(|span| (span.start.line, span.start.column));
            let typed = type_text.is_some_and(|type_name| !type_name.is_empty());
            names.into_iter().filter_map(move |read| {
                let (line, column) = start?;
                Some(Read {
                    name: read,
                    line,
                    column,
                    typed,
                })
            })
        })
        .collect()
}
