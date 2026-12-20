//! The text of a command as `BASH_COMMAND` shows it: each word as the script wrote it, before
//! any expansion, with each redirection in a normal form.

use brush_parser::ast::{
    self, CommandPrefixOrSuffixItem, IoFileRedirectKind, IoFileRedirectTarget, IoRedirect,
};

/// Returns the text of a simple command. `name` replaces the command word when an alias
/// gives the words that the command runs.
pub(crate) fn simple_command_text(command: &ast::SimpleCommand, name: Option<String>) -> String {
    let prefix = command.prefix.iter().flat_map(|prefix| prefix.0.iter());
    let suffix = command.suffix.iter().flat_map(|suffix| suffix.0.iter());
    let name = name.or_else(|| command.word_or_name.as_ref().map(|word| word.value.clone()));

    let mut here_documents = vec![];
    let mut words: Vec<String> = prefix
        .map(|item| item_text(item, &mut here_documents))
        .collect();
    words.extend(name);
    words.extend(suffix.map(|item| item_text(item, &mut here_documents)));

    let mut text = words.join(" ");
    for here_document in here_documents {
        text.push('\n');
        text.push_str(&here_document.doc.value);
        text.push_str(&unquoted(&here_document.here_end.value));
        text.push('\n');
    }
    text
}

fn item_text<'a>(
    item: &'a CommandPrefixOrSuffixItem,
    here_documents: &mut Vec<&'a ast::IoHereDocument>,
) -> String {
    match item {
        CommandPrefixOrSuffixItem::Word(word)
        | CommandPrefixOrSuffixItem::AssignmentWord(_, word) => word.value.clone(),
        CommandPrefixOrSuffixItem::ProcessSubstitution(kind, subshell) => {
            std::format!("{kind}({})", subshell.list)
        }
        CommandPrefixOrSuffixItem::IoRedirect(redirect) => match redirect {
            IoRedirect::File(fd, kind, target) => file_redirect_text(*fd, kind, target),
            IoRedirect::HereString(fd, word) => std::format!("{}<<< {word}", fd_text(*fd, 0)),
            IoRedirect::OutputAndError(word, true) => std::format!("&>> {word}"),
            IoRedirect::OutputAndError(word, false) => std::format!("&> {word}"),
            IoRedirect::HereDocument(fd, here_document) => {
                here_documents.push(here_document);
                let dash = if here_document.remove_tabs { "-" } else { "" };
                std::format!("{}<<{dash}{}", fd_text(*fd, 0), here_document.here_end)
            }
        },
    }
}

fn file_redirect_text(
    fd: Option<ast::IoFd>,
    kind: &IoFileRedirectKind,
    target: &IoFileRedirectTarget,
) -> String {
    let target = match target {
        IoFileRedirectTarget::Filename(word) | IoFileRedirectTarget::Duplicate(word) => {
            word.value.clone()
        }
        IoFileRedirectTarget::Fd(fd) => fd.to_string(),
        IoFileRedirectTarget::ProcessSubstitution(kind, subshell) => {
            std::format!("{kind}({})", subshell.list)
        }
    };

    let default_fd = match kind {
        IoFileRedirectKind::Read
        | IoFileRedirectKind::ReadAndWrite
        | IoFileRedirectKind::DuplicateInput => 0,
        _ => 1,
    };

    match kind {
        IoFileRedirectKind::DuplicateInput | IoFileRedirectKind::DuplicateOutput
            if names_fd(&target) =>
        {
            std::format!("{}{kind}{target}", fd.unwrap_or(default_fd))
        }
        IoFileRedirectKind::DuplicateInput | IoFileRedirectKind::DuplicateOutput => {
            std::format!("{}{kind}{target}", fd_text(fd, default_fd))
        }
        _ => std::format!("{}{kind} {target}", fd_text(fd, default_fd)),
    }
}

/// Returns the text of an explicit fd, but none for the fd that the operator uses by default.
fn fd_text(fd: Option<ast::IoFd>, default_fd: ast::IoFd) -> String {
    fd.filter(|fd| *fd != default_fd)
        .map(|fd| fd.to_string())
        .unwrap_or_default()
}

/// Returns whether the target of a duplication is a literal fd, `-`, or an fd and a `-`.
fn names_fd(target: &str) -> bool {
    let digits = target.strip_suffix('-').unwrap_or(target);
    digits.chars().all(|c| c.is_ascii_digit())
}

fn unquoted(here_end: &str) -> String {
    here_end
        .chars()
        .filter(|c| !matches!(c, '\'' | '"' | '\\'))
        .collect()
}

/// Returns the text of an iteration of a `for` loop.
pub(crate) fn for_text(command: &ast::ForClauseCommand) -> String {
    let values = command.values.as_ref().map_or_else(
        || String::from("\"$@\""),
        |values| {
            values
                .iter()
                .map(|value| value.value.as_str())
                .collect::<Vec<_>>()
                .join(" ")
        },
    );
    std::format!("for {} in {values}", command.variable_name)
}

/// Returns the text of a `case` command.
pub(crate) fn case_text(command: &ast::CaseClauseCommand) -> String {
    std::format!("case {} in ", command.value)
}

/// Returns the text of an arithmetic command.
pub(crate) fn arithmetic_text(command: &ast::ArithmeticCommand) -> String {
    std::format!("(({}))", command.expr.value)
}

/// Returns the text of a part of an arithmetic `for` loop. An empty part shows as `1`.
pub(crate) fn arithmetic_for_part_text(part: Option<&ast::UnexpandedArithmeticExpr>) -> String {
    let expr = part
        .map(|part| part.value.trim_start())
        .filter(|value| !value.is_empty())
        .unwrap_or("1");
    std::format!("(({expr}))")
}

/// Returns the text of a conditional command.
pub(crate) fn extended_test_text(command: &ast::ExtendedTestExprCommand) -> String {
    std::format!("[[ {} ]]", command.expr)
}
