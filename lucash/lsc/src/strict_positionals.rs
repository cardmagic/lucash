//! The strict rule for positional parameters: a typed function uses its
//! parameter names, not `$1` or `$@`. Also the parts of a typed declaration
//! that the user wrote: the value in the prefix assignment of
//! `__lucash_type`.

use std::collections::BTreeSet;

use brush_parser::ast::{CommandPrefixOrSuffixItem, SimpleCommand, Word};
use lucash_syntax::TypedFunction;

use crate::{
    Diagnostic,
    calls::{Found, walk_function},
    expansions, generated, numbers,
    strong::at_word,
    words::all_words,
};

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
        .flat_map(|definition| body_errors(file, &walk_function(definition), &bindings))
        .collect();
    errors.into_iter().collect()
}

/// Checks Bash words and parsed initializer expressions from a typed body.
fn body_errors(file: &str, body: &Found<'_>, bindings: &[&SimpleCommand]) -> Vec<Diagnostic> {
    let mut errors: Vec<_> = user_words(body, bindings)
        .into_iter()
        .flat_map(|word| {
            expansions::parameters(&word.value)
                .into_iter()
                .filter(|text| is_positional(text))
                .filter_map(move |text| at_word(file, word, positional_message(&text)))
        })
        .collect();
    errors.extend(
        body.commands
            .iter()
            .flat_map(|command| initializer_errors(file, command)),
    );
    errors
}

fn positional_message(text: &str) -> String {
    format!("a typed function uses its parameter names, not `{text}`")
}

fn initializer_errors(file: &str, command: &SimpleCommand) -> Vec<Diagnostic> {
    let Some(name) = command
        .word_or_name
        .as_ref()
        .filter(|word| word.value == "__lucash_declare")
    else {
        return Vec::new();
    };
    let Some(expression) = crate::arguments(command).nth(3).and_then(|word| {
        lucash_syntax::expression::parse(&brush_parser::unquote_str(&word.value)).ok()
    }) else {
        return Vec::new();
    };
    crate::contract_names::free_names(&expression, &[])
        .into_iter()
        .filter(|parameter| {
            !parameter.is_empty()
                && parameter.bytes().all(|byte| byte.is_ascii_digit())
                && !parameter.trim_matches('0').is_empty()
        })
        .filter_map(|parameter| {
            at_word(file, name, positional_message(&format!("${{{parameter}}}")))
        })
        .collect()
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
        arithmetic: Vec::new(),
        subshells: Vec::new(),
    };
    let mut words = all_words(&user);
    words.extend(
        body.commands
            .iter()
            .filter(|command| is_type_call(command))
            .flat_map(|command| prefix_words(command)),
    );
    words
}

pub fn is_generated(command: &SimpleCommand, bindings: &[&SimpleCommand]) -> bool {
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

/// Returns `true` for the call that attaches a type in a typed declaration.
/// Its prefix assignment holds the value that the user wrote, and its
/// arguments are generated.
pub fn is_type_call(command: &SimpleCommand) -> bool {
    command
        .word_or_name
        .as_ref()
        .is_some_and(|name| name.value == "__lucash_type")
}

pub fn prefix_items(command: &SimpleCommand) -> impl Iterator<Item = &CommandPrefixOrSuffixItem> {
    command.prefix.iter().flat_map(|list| list.0.iter())
}

/// Returns the words of the prefix assignments of a command.
pub fn prefix_words(command: &SimpleCommand) -> impl Iterator<Item = &Word> {
    prefix_items(command).filter_map(|item| match item {
        CommandPrefixOrSuffixItem::AssignmentWord(_assignment, word) => Some(word),
        CommandPrefixOrSuffixItem::Word(_)
        | CommandPrefixOrSuffixItem::IoRedirect(_)
        | CommandPrefixOrSuffixItem::ProcessSubstitution(..) => None,
    })
}
