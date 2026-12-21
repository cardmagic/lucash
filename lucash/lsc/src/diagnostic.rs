//! Type errors and their text.

use std::fmt;

/// One type error in a script.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub struct Diagnostic {
    file: String,
    location: Option<(usize, usize)>,
    message: String,
    note: bool,
    columns: Columns,
}

/// The text in which the column of a diagnostic counts.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Columns {
    /// The translated bash that the parser reads.
    Translated,
    /// The text of the script.
    Source,
}

impl Diagnostic {
    /// Returns an error at a line and a column of a file.
    pub fn at(file: &str, line: usize, column: usize, message: String) -> Self {
        Self {
            file: file.to_owned(),
            location: Some((line, column)),
            message,
            note: false,
            columns: Columns::Translated,
        }
    }

    /// Returns an error for a whole file.
    pub fn in_file(file: &str, message: String) -> Self {
        Self {
            file: file.to_owned(),
            location: None,
            message,
            note: false,
            columns: Columns::Translated,
        }
    }
}

impl Diagnostic {
    pub(crate) const fn position(&self) -> Option<(usize, usize)> {
        self.location
    }

    /// Returns the same error with a column in the text of the script, not
    /// in the translated bash. Its column does not move.
    pub(crate) const fn in_source(mut self) -> Self {
        self.columns = Columns::Source;
        self
    }

    /// Returns `true` if the column counts in the text of the script.
    pub(crate) const fn has_source_column(&self) -> bool {
        matches!(self.columns, Columns::Source)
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
