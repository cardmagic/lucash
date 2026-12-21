//! The place of a read in the text of the script, and the text that an
//! error shows for it. A read in the translated bash has the column of the
//! translated line. Most lines do not change, but a typed declaration or a
//! call with a block does, so the column comes from the same occurrence of
//! the name in the source line.

use super::name_uses::{Form, Read};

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
    let name: Vec<char> = read.name.chars().collect();
    let column = match read.form {
        Form::Expression => first_from(&source, &name, read.place.column),
        Form::Expansion | Form::Bare => {
            let translated = chars(lines.translated.get(index));
            first_from(&translated, &name, read.place.column)
                .and_then(|column| in_source(&translated, &source, &name, column))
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

/// Returns the first occurrence of a name at or after a column.
fn first_from(line: &[char], name: &[char], column: usize) -> Option<usize> {
    occurrences(line, name)
        .into_iter()
        .find(|start| *start >= column)
}

/// Returns the column in the source line of the occurrence of a name at a
/// column of the translated line: the occurrence with the same number.
fn in_source(translated: &[char], source: &[char], name: &[char], column: usize) -> Option<usize> {
    if translated == source {
        return Some(column);
    }
    let before = occurrences(translated, name)
        .into_iter()
        .filter(|start| *start < column)
        .count();
    let found = occurrences(source, name);
    found.get(before).or_else(|| found.first()).copied()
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
