//! The name that a typo was likely meant to be: a name with the same
//! letters in another case, or a name a few edits away.

use crate::strict_reads::is_environment_name;

/// Returns the known name nearest to `name`, if one is near enough. A name
/// in another case is the nearest. Then a name of 4 characters or fewer can
/// be 1 edit away, and a longer name 2 edits. An edit adds, removes, or
/// changes a character, or swaps two characters next to each other. A tie
/// gives the first name in sorted order.
///
/// A name in uppercase does not match the same name in lowercase:
/// `declare region: string = "$REGION"` reads an environment variable into
/// a name of the file, and it is not a typo.
pub fn near_name<'known>(
    name: &str,
    known: impl IntoIterator<Item = &'known str>,
) -> Option<&'known str> {
    let limit = if name.chars().count() <= 4 { 1 } else { 2 };
    let environment = is_environment_name(name);
    known
        .into_iter()
        .filter(|candidate| *candidate != name)
        .filter_map(|candidate| {
            if candidate.eq_ignore_ascii_case(name) {
                return (!environment).then_some((0, candidate));
            }
            let distance = edit_distance(name, candidate);
            (distance <= limit).then_some((distance, candidate))
        })
        .min()
        .map(|(_distance, candidate)| candidate)
}

/// Returns the number of edits from one text to another: adds, removes,
/// changes, and swaps of two characters next to each other.
pub fn edit_distance(from: &str, to: &str) -> usize {
    let from: Vec<char> = from.chars().collect();
    let to: Vec<char> = to.chars().collect();
    let mut before: Vec<usize> = Vec::new();
    let mut previous: Vec<usize> = (0..=to.len()).collect();
    for (row, letter) in from.iter().enumerate() {
        let mut current = vec![row + 1];
        for (column, other) in to.iter().enumerate() {
            let cost = usize::from(letter != other);
            let mut best = cell(&previous, column + 1)
                .saturating_add(1)
                .min(cell(&current, column).saturating_add(1))
                .min(cell(&previous, column).saturating_add(cost));
            if swapped(&from, &to, row, column) {
                best = best.min(cell(&before, column.saturating_sub(1)).saturating_add(1));
            }
            current.push(best);
        }
        before = std::mem::replace(&mut previous, current);
    }
    previous.last().copied().unwrap_or_default()
}

/// Returns the value of a cell of a row of the table, or a value larger
/// than each distance for a cell that is not there.
fn cell(row: &[usize], index: usize) -> usize {
    row.get(index).copied().unwrap_or(usize::MAX)
}

/// Returns `true` if the two characters that end at `row` in `from` are
/// the two characters that end at `column` in `to`, in the other order.
fn swapped(from: &[char], to: &[char], row: usize, column: usize) -> bool {
    row > 0
        && column > 0
        && from.get(row) == to.get(column - 1)
        && from.get(row - 1) == to.get(column)
}
