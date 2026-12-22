//! The names that a program reads and sets, at any depth: in its words, in
//! the bodies of heredocs, in arithmetic, and in the text of command
//! substitutions. Bash has dynamic scope, so a name that any line sets
//! counts for each line of the file.

use std::collections::BTreeSet;

use brush_parser::{
    SourcePosition,
    ast::{IoHereDocument, IoRedirect, Program},
};

use super::word_uses::{TextKind, text_uses};
use crate::{
    calls::{self, Found, LastPipe},
    words::all_words,
};

/// A place in a text: a line and a column, each from 1.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Place {
    /// The line.
    pub line: usize,
    /// The column, in characters.
    pub column: usize,
}

impl Place {
    /// The first character of a text.
    pub const START: Self = Self { line: 1, column: 1 };

    /// Returns the place after `text`, when `text` starts at this place.
    pub fn after(self, text: &str) -> Self {
        match text.rsplit_once('\n') {
            Some((before, last)) => Self {
                line: self.line + before.matches('\n').count() + 1,
                column: last.chars().count() + 1,
            },
            None => Self {
                line: self.line,
                column: self.column + text.chars().count(),
            },
        }
    }

    /// Returns the place of a position in an inner text that starts at
    /// this place, such as the text of a command substitution.
    pub const fn inner(self, position: &SourcePosition) -> Self {
        if position.line <= 1 {
            return Self {
                line: self.line,
                column: self.column + position.column.saturating_sub(1),
            };
        }
        Self {
            line: self.line + position.line - 1,
            column: position.column,
        }
    }
}

/// How a read names its value.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Form {
    /// A bash expansion, such as `$name` or `${name}`, in the translated
    /// bash.
    Expansion,
    /// A bare name in arithmetic, such as `name` in `$(( name + 1 ))`, in
    /// the translated bash.
    Bare,
    /// A name in a lucash expression, as `name` or `$name`. Its place is in
    /// the text of the script.
    Expression,
}

/// One read of a name.
#[derive(Debug)]
pub struct Read {
    /// The name.
    pub name: String,
    /// The place of the read, or a place before it on the same line.
    pub place: Place,
    /// How the read names its value.
    pub form: Form,
    /// The number of earlier places of the name, from `place`, that are
    /// not this read, such as the first `count` in `(( count + count ))`.
    pub skip: usize,
}

/// The reads of names and the names that are set.
#[derive(Default)]
pub struct Uses {
    /// Each read, in no particular order.
    pub reads: Vec<Read>,
    /// Each name that a line sets or declares.
    pub sets: BTreeSet<String>,
    /// `true` if lsc cannot parse a word, a command substitution, or an
    /// arithmetic expression. Its names are then not known.
    pub unreadable: bool,
    /// `true` if the code runs `source`, `.`, or `eval`, also in a command
    /// substitution. That code can set names that lsc cannot see.
    pub unseen: bool,
    /// Where the last command of a pipeline runs. It is a setting, not a
    /// result: the uses of a command substitution take it from the uses
    /// around it.
    pub pipeline: LastPipe,
}

impl Uses {
    /// Returns empty uses with a setting for the last command of a pipeline.
    pub fn with(pipeline: LastPipe) -> Self {
        Self {
            pipeline,
            ..Self::default()
        }
    }

    /// Adds a read of a name.
    pub fn read(&mut self, name: &str, place: Place, form: Form) {
        self.reads.push(Read {
            name: name.to_owned(),
            place,
            form,
            skip: 0,
        });
    }

    /// Adds a name that a line sets.
    pub fn set(&mut self, name: &str) {
        self.sets.insert(name.to_owned());
    }

    /// Returns the uses of a subshell as the shell around it sees them: the
    /// reads that the sets of the subshell do not satisfy, and no sets,
    /// because an assignment in a subshell does not reach its parent.
    #[must_use]
    pub fn closed(self) -> Self {
        let sets = self.sets;
        Self {
            reads: self
                .reads
                .into_iter()
                .filter(|read| !sets.contains(&read.name))
                .collect(),
            sets: BTreeSet::new(),
            ..self
        }
    }

    /// Adds the reads and the names of other uses.
    pub fn extend(&mut self, other: Self) {
        self.reads.extend(other.reads);
        self.sets.extend(other.sets);
        self.unreadable |= other.unreadable;
        self.unseen |= other.unseen;
    }
}

/// Returns the uses of a program whose text starts at `origin`. A set in a
/// subshell counts only for the reads in that subshell.
pub fn program_uses(program: &Program, origin: Place, pipeline: LastPipe) -> Uses {
    scoped_uses(&calls::walk_scoped(program, pipeline), (origin, pipeline))
}

/// Returns the uses of the parts of a program without its subshells, and
/// the closed uses of each subshell.
fn scoped_uses(found: &Found<'_>, (origin, pipeline): (Place, LastPipe)) -> Uses {
    let mut uses = found_uses(found, origin, pipeline);
    for subshell in &found.subshells {
        let inner = scoped_uses(
            &calls::walk_subshell(subshell, pipeline),
            (origin, pipeline),
        );
        uses.extend(inner.closed());
    }
    uses
}

/// Returns the uses in the parts of a program whose text starts at
/// `origin`.
pub fn found_uses(found: &Found<'_>, origin: Place, pipeline: LastPipe) -> Uses {
    let mut uses = Uses {
        unseen: super::runs_unseen_code(found),
        ..Uses::with(pipeline)
    };
    for word in all_words(found) {
        if let Some(span) = &word.loc {
            text_uses(
                &word.value,
                origin.inner(&span.start),
                TextKind::Word,
                &mut uses,
            );
        }
    }
    for document in found
        .redirects
        .iter()
        .filter_map(|redirect| heredoc(redirect))
    {
        if let Some(span) = &document.doc.loc {
            let place = origin.inner(&span.start);
            text_uses(&document.doc.value, place, TextKind::HereDoc, &mut uses);
        }
    }
    for test in &found.tests {
        super::arithmetic_uses::test_uses(&test.expr, origin, &mut uses);
    }
    for (expression, span) in &found.arithmetic {
        let place = origin.inner(&span.start);
        super::arithmetic_uses::arithmetic_uses(&expression.value, place, &mut uses);
    }
    super::set_commands::collect(found, origin, &mut uses);
    uses
}

/// Returns a heredoc whose body bash expands: its delimiter has no quotes.
const fn heredoc(redirect: &IoRedirect) -> Option<&IoHereDocument> {
    match redirect {
        IoRedirect::HereDocument(_fd, document) if document.requires_expansion => Some(document),
        IoRedirect::HereDocument(..)
        | IoRedirect::File(..)
        | IoRedirect::HereString(..)
        | IoRedirect::OutputAndError(..) => None,
    }
}
