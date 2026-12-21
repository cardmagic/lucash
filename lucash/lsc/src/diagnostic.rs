//! Type errors and their text.

use std::fmt;

/// One type error in a script.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub struct Diagnostic {
    file: String,
    location: Option<(usize, usize)>,
    message: String,
    note: bool,
}

impl Diagnostic {
    /// Returns an error at a line and a column of a file.
    pub fn at(file: &str, line: usize, column: usize, message: String) -> Self {
        Self {
            file: file.to_owned(),
            location: Some((line, column)),
            message,
            note: false,
        }
    }

    /// Returns an error for a whole file.
    pub fn in_file(file: &str, message: String) -> Self {
        Self {
            file: file.to_owned(),
            location: None,
            message,
            note: false,
        }
    }
}

impl Diagnostic {
    pub(crate) const fn position(&self) -> Option<(usize, usize)> {
        self.location
    }

    pub(crate) const fn into_note(mut self) -> Self {
        self.note = true;
        self
    }

    pub(crate) const fn is_error(&self) -> bool {
        !self.note
    }

    /// Returns the line of the error, or `None` for an error in a whole
    /// file.
    pub fn line(&self) -> Option<usize> {
        self.location.map(|(line, _column)| line)
    }

    /// Returns the same error at another line and column. An error in the
    /// text of a command substitution moves to the word that holds it.
    #[must_use]
    pub fn moved_to(self, line: usize, column: usize) -> Self {
        Self {
            location: Some((line, column)),
            ..self
        }
    }
}

impl fmt::Display for Diagnostic {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        let kind = if self.note { "note" } else { "error" };
        match self.location {
            Some((line, column)) => write!(
                formatter,
                "{}:{line}:{column}: {kind}: {}",
                self.file, self.message
            ),
            None => write!(formatter, "{}: {kind}: {}", self.file, self.message),
        }
    }
}
