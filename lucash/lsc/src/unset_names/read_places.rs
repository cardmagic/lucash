//! The place of a read in the text of the script, and the text that an
//! error shows for it. A read in the translated bash has the column of the
//! translated line. Most lines do not change, but a typed declaration or a
//! call with a block does, so the column comes from the same occurrence of
//! the name in the source line.

use super::name_uses::{Form, Read};

#[cfg(test)]
mod tests;

/// The lines of a script and of its translated bash.
pub struct Lines<'text> {
    /// The lines of the script.
    pub source: Vec<&'text str>,
    /// The lines of the translated bash, one for each line of the script.
    pub translated: Vec<&'text str>,
}

/// The place of a read in the script, and the text that names it.
pub struct Located {
    /// The line, from 1.
    pub line: usize,
    /// The column, from 1.
    pub column: usize,
    /// `$name` for an expansion, or `name` for a bare name.
    pub shown: String,
}

/// Returns the place of a read in the script.
pub fn locate(read: &Read, lines: &Lines<'_>) -> Located {
    let index = read.place.line.saturating_sub(1);
    let source = chars(lines.source.get(index));
    let word = Word {
        name: read.name.chars().collect(),
        form: read.form,
    };
    let column = match read.form {
        Form::Expression => word.nth_from(&source, read.place.column, read.skip),
        Form::Expansion | Form::Bare => {
            let translated = chars(lines.translated.get(index));
            word.nth_from(&translated, read.place.column, read.skip)
                .and_then(|column| word.in_source(&translated, &source, column))
        }
    };
    let default = match read.form {
        Form::Expansion => Shown::Expansion,
        Form::Bare | Form::Expression => Shown::Bare,
    };
    let Some(column) = column else {
        return located(read, read.place.column, default);
    };
    let dollar = match read.form {
        Form::Bare => None,
        Form::Expansion | Form::Expression => dollar_before(&source, column),
    };
    dollar.map_or_else(
        || located(read, column, default),
        |start| located(read, start, Shown::Expansion),
    )
}

/// The name of a read, and how the read names it.
struct Word {
    name: Vec<char>,
    form: Form,
}

impl Word {
    /// Returns the column of each place of the name in a line. A bare name
    /// in arithmetic is not the name of an expansion such as `$name`.
    fn places(&self, line: &[char]) -> Vec<usize> {
        occurrences(line, &self.name)
            .into_iter()
            .filter(|column| self.form != Form::Bare || dollar_before(line, *column).is_none())
            .collect()
    }

    /// Returns the place of the name at or after a column, after `skip`
    /// places.
    fn nth_from(&self, line: &[char], column: usize, skip: usize) -> Option<usize> {
        self.places(line)
            .into_iter()
            .filter(|start| *start >= column)
            .nth(skip)
    }

    /// Returns the column in the source line of the place of the name at a
    /// column of the translated line: the place with the same number, or
    /// `None` if the source line has no such place.
    fn in_source(&self, translated: &[char], source: &[char], column: usize) -> Option<usize> {
        if translated == source {
            return Some(column);
        }
        let before = self
            .places(translated)
            .into_iter()
            .filter(|start| *start < column)
            .count();
        self.places(source).get(before).copied()
    }
}

/// How an error shows a name.
#[derive(Clone, Copy)]
enum Shown {
    /// As `$name`.
    Expansion,
    /// As `name`.
    Bare,
}

fn located(read: &Read, column: usize, shown: Shown) -> Located {
    let shown = match shown {
        Shown::Expansion => format!("${}", read.name),
        Shown::Bare => read.name.clone(),
    };
    Located {
        line: read.place.line,
        column,
        shown,
    }
}

fn chars(line: Option<&&str>) -> Vec<char> {
    line.map_or_else(Vec::new, |text| text.chars().collect())
}

/// Returns the column of each occurrence of a name as a whole word.
fn occurrences(line: &[char], name: &[char]) -> Vec<usize> {
    if name.is_empty() {
        return Vec::new();
    }
    line.windows(name.len())
        .enumerate()
        .filter(|(start, window)| {
            *window == name
                && !start
                    .checked_sub(1)
                    .and_then(|before| line.get(before))
                    .is_some_and(|character| is_name_character(*character))
                && !line
                    .get(start + name.len())
                    .is_some_and(|character| is_name_character(*character))
        })
        .map(|(start, _window)| start + 1)
        .collect()
}

const fn is_name_character(character: char) -> bool {
    character == '_' || character.is_ascii_alphanumeric()
}

/// Returns the column of the `$` of an expansion whose name starts at a
/// column, as in `$name`, `${name}`, `${#name}`, or `${!name[@]}`.
fn dollar_before(line: &[char], column: usize) -> Option<usize> {
    let mut index = column.checked_sub(2)?;
    for _step in 0..2 {
        if matches!(line.get(index), Some('{' | '#' | '!')) {
            index = index.checked_sub(1)?;
        }
    }
    (line.get(index) == Some(&'$')).then_some(index + 1)
}
