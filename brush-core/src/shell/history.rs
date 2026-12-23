//! History management for shells.

use std::{collections::BTreeSet, path::PathBuf};

use crate::{error, history::HistoryControl, openfiles};

impl<SE: crate::extensions::ShellExtensions> crate::Shell<SE> {
    pub(super) fn load_history(&self) -> Result<Option<crate::history::History>, error::Error> {
        const MAX_FILE_SIZE_FOR_HISTORY_IMPORT: u64 = 1024 * 1024 * 1024; // 1 GiB

        let Some(history_path) = self.history_file_path() else {
            return Ok(None);
        };

        let mut options = std::fs::File::options();
        options.read(true);

        let mut history_file =
            self.open_file(&options, history_path, &self.default_exec_params())?;

        // Check on the file's size.
        if let openfiles::OpenFile::File(file) = &mut history_file {
            let file_metadata = file.metadata()?;
            let file_size = file_metadata.len();

            // If the file is empty, no reason to try reading it. Note that this will also
            // end up excluding non-regular files that report a 0 file size but appear
            // to have contents when read.
            if file_size == 0 {
                return Ok(None);
            }

            // Bail if the file is unrealistically large. For now we just refuse to import it.
            if file_size > MAX_FILE_SIZE_FOR_HISTORY_IMPORT {
                return Err(error::ErrorKind::HistoryFileTooLargeToImport.into());
            }
        }

        let history = crate::history::History::import(history_file)?;
        Ok(Some(history))
    }

    /// Returns the path to the history file used by the shell, if one is set.
    pub fn history_file_path(&self) -> Option<PathBuf> {
        self.env_str("HISTFILE")
            .filter(|s| !s.is_empty())
            .map(|s| PathBuf::from(s.into_owned()))
    }

    /// Returns the path to the history file used by the shell, if one is set.
    pub fn history_time_format(&self) -> Option<String> {
        self.env_str("HISTTIMEFORMAT").map(|s| s.into_owned())
    }

    /// Saves history back to any backing storage.
    pub fn save_history(&mut self) -> Result<(), error::Error> {
        if let Some(history_file_path) = self.history_file_path()
            && self.options.enable_command_history
            && let Some(history) = &mut self.history
        {
            // See if there's *any* time format configured. That triggers writing out
            // timestamps.
            let write_timestamps = self.env.is_set("HISTTIMEFORMAT");

            // TODO(history): Observe options.append_to_history_file
            history.flush(
                history_file_path,
                true, /* append? */
                true, /* unsaved items only? */
                write_timestamps,
            )?;
        }

        Ok(())
    }

    /// Adds a command to history. Like bash, an interactive shell leaves it out or makes room
    /// for it as the colon-separated values of `HISTCONTROL` say:
    ///
    /// - `ignorespace`: leave it out if it starts with a space.
    /// - `ignoredups`: leave it out if it's the same as the last entry.
    /// - `ignoreboth`: both of those.
    /// - `erasedups`: first remove any earlier entries the same as it.
    pub fn add_to_history(&mut self, command: &str) -> Result<(), error::Error> {
        if !self.options.save_multiline_cmds_in_history && command.contains('\n') {
            for line in command.lines().filter(|line| !line.trim().is_empty()) {
                self.add_to_history(line)?;
            }
            return Ok(());
        }
        let options = &self.options;
        let joined = (options.save_multiline_cmds_in_history
            && !options.embed_newlines_in_multiline_cmds_in_history)
            .then(|| join_command_lines(command));
        let command = joined.as_deref().unwrap_or(command);
        let controls = if self.options.interactive {
            self.env_str("HISTCONTROL")
                .map(|value| HistoryControl::parse_list(&value))
                .unwrap_or_default()
        } else {
            BTreeSet::new()
        };

        let ignore = self
            .env_str("HISTIGNORE")
            .filter(|_| self.options.interactive);
        let ignore = ignore.map(|patterns| patterns.into_owned());
        let extglob = self.options.extended_globbing;
        let Some(history) = &mut self.history else {
            return Ok(());
        };
        history.has_current_line = false;
        history.replaced_line = false;
        if !self.options.enable_command_history {
            return Ok(());
        }

        if controls.contains(&HistoryControl::IgnoreSpace) && command.starts_with(' ') {
            return Ok(());
        }

        // Like bash, save the command as typed, surrounding whitespace and all, but leave out
        // blank ones.
        if command.trim().is_empty() {
            return Ok(());
        }

        if controls.contains(&HistoryControl::IgnoreDups)
            && history
                .last()
                .is_some_and(|last| last.command_line == command)
        {
            return Ok(());
        }
        if ignore.is_some_and(|ignore| history_ignores(&ignore, command, history, extglob)) {
            return Ok(());
        }
        if controls.contains(&HistoryControl::EraseDups) {
            history.retain(|item| item.command_line != command);
        }

        history.add(crate::history::Item {
            id: 0,
            command_line: command.to_owned(),
            timestamp: Some(crate::history::ItemTimestamp::now()),
            dirty: true,
        })?;
        history.has_current_line = true;

        Ok(())
    }
}

/// Joins the lines of a command as `cmdhist` does: a newline that ends a command becomes
/// `; `, and one after a word or an operator that needs more of the command becomes a space.
/// A command with a here doc keeps its newlines.
fn join_command_lines(command: &str) -> String {
    use brush_parser::Token;
    let tokens = brush_parser::tokenize_str(command).unwrap_or_default();
    let (mut joined, mut copied) = (String::new(), 0);
    for (index, token) in tokens.iter().enumerate() {
        match token {
            Token::Operator(op, _) if op.starts_with("<<") && op != "<<<" => {
                return format!("{}\n", command.trim_end_matches('\n'));
            }
            Token::Operator(op, span) if op == "\n" => {
                let at = span.start.byte_offset;
                let before: Vec<&Token> = tokens.iter().take(index).rev().take(3).collect();
                joined.push_str(&drop_continuations(
                    command.get(copied..at).unwrap_or_default(),
                ));
                let rest = command.get(at..).unwrap_or_default();
                if rest.starts_with('#') {
                    let end = at + rest.find('\n').map_or(rest.len(), |newline| newline + 1);
                    joined.push_str(command.get(at..end).unwrap_or_default());
                    copied = end;
                    continue;
                }
                joined.push_str(if needs_more(&before) { " " } else { "; " });
                copied = at + 1;
            }
            _ => (),
        }
    }
    joined + &drop_continuations(command.get(copied..).unwrap_or_default())
}

/// Removes each backslash newline outside quotes, as bash's history does.
fn drop_continuations(text: &str) -> String {
    let (mut kept, mut quote) = (String::with_capacity(text.len()), None);
    let mut chars = text.chars().peekable();
    while let Some(c) = chars.next() {
        match (quote, c) {
            (None, '\\') if chars.peek() == Some(&'\n') => {
                chars.next();
                continue;
            }
            (None | Some('"'), '\\') => {
                kept.push(c);
                kept.extend(chars.next());
                continue;
            }
            (None, '\'' | '"') => quote = Some(c),
            (Some(open), _) if c == open => quote = None,
            _ => (),
        }
        kept.push(c);
    }
    kept
}

/// Returns whether a command needs more after the given tokens, the last first.
fn needs_more(before: &[&brush_parser::Token]) -> bool {
    use brush_parser::Token;
    const OPENERS: [&str; 9] = [
        "do", "then", "else", "elif", "if", "while", "until", "{", "!",
    ];
    match before {
        [Token::Operator(op, _), rest @ ..] => {
            op != ")" || matches!(rest.first(), Some(Token::Operator(open, _)) if open == "(")
        }
        [Token::Word(word, _), _, Token::Word(keyword, _), ..] if word == "in" => {
            matches!(keyword.as_str(), "case" | "for" | "select")
        }
        [Token::Word(word, _), rest @ ..] => {
            OPENERS.contains(&word.as_str())
                && !matches!(rest.first(), Some(Token::Word(prev, _)) if !OPENERS.contains(&prev.as_str()))
        }
        [] => false,
    }
}

/// Returns whether one of the colon-separated patterns of `HISTIGNORE` matches all of
/// `command`. `&` matches the newest entry. A colon in brackets, or after `\`, is part of
/// a pattern.
fn history_ignores(
    ignore: &str,
    command: &str,
    history: &crate::history::History,
    extglob: bool,
) -> bool {
    let mut patterns = vec![String::new()];
    let (mut escaped, mut brackets) = (false, 0_usize);
    for c in ignore.chars() {
        if c == ':' && !escaped && brackets == 0 {
            patterns.push(String::new());
        } else if let Some(pattern) = patterns.last_mut() {
            pattern.push(c);
        }
        match c {
            '[' if !escaped => brackets += 1,
            ']' if !escaped => brackets = brackets.saturating_sub(1),
            _ => (),
        }
        escaped = c == '\\' && !escaped;
    }
    patterns.into_iter().any(|pattern| match pattern.as_str() {
        "&" => history
            .last()
            .is_some_and(|last| last.command_line == command),
        _ => crate::patterns::Pattern::from(pattern)
            .set_extended_globbing(extglob)
            .exactly_matches(command)
            .unwrap_or(false),
    })
}
