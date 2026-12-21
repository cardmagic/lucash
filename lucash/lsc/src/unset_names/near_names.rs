//! The name that a typo was likely meant to be: a name with the same
//! letters in another case, or a name a few edits away.

use std::collections::BTreeMap;

use crate::strict_reads::is_environment_name;

/// Returns the known name nearest to `name`, if one is near enough. A name
/// in another case is the nearest. Then a name of 4 characters or fewer can
/// be 1 edit away, and a longer name 2 edits. An edit adds, removes, or
/// changes a character, or swaps two characters (see `edit_distance`). A
/// tie gives the first name in sorted order.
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
/// changes, and swaps of two characters. The two characters of a swap can
/// have other edits between them, so `caxyz` is 2 edits from `abcxyz`: one
/// swap of `c` and `a`, and one add of `b` between them.
pub fn edit_distance(from: &str, to: &str) -> usize {
    let from: Vec<char> = from.chars().collect();
    let to: Vec<char> = to.chars().collect();
    let mut table = Table::new(from.len(), to.len());
    let mut last_row: BTreeMap<char, usize> = BTreeMap::new();
    for (row, letter) in (1..).zip(&from) {
        let mut last_column = 0;
        for (column, other) in (1..).zip(&to) {
            let swap = Swap {
                row: last_row.get(other).copied().unwrap_or(0),
                column: last_column,
            };
            let same = letter == other;
            if same {
                last_column = column;
            }
            table.fill(row, column, (usize::from(!same), swap));
        }
        last_row.insert(*letter, row);
    }
    table.get(from.len() + 1, to.len() + 1)
}

/// The last row whose character is the character of this column, and the
/// last column whose character is the character of this row.
#[derive(Clone, Copy)]
struct Swap {
    row: usize,
    column: usize,
}

/// The table of distances between the first characters of two texts. Row
/// and column 0 hold a value larger than each distance, and row and column
/// 1 hold the distance from the empty text.
struct Table {
    cells: Vec<usize>,
    width: usize,
}

impl Table {
    fn new(rows: usize, columns: usize) -> Self {
        let larger = rows + columns;
        let width = columns + 2;
        let mut table = Self {
            cells: vec![larger; (rows + 2) * width],
            width,
        };
        for row in 0..=rows {
            table.set(row + 1, 1, row);
        }
        for column in 0..=columns {
            table.set(1, column + 1, column);
        }
        table
    }

    fn get(&self, row: usize, column: usize) -> usize {
        self.cells
            .get(row * self.width + column)
            .copied()
            .unwrap_or(usize::MAX)
    }

    fn set(&mut self, row: usize, column: usize, value: usize) {
        if let Some(cell) = self.cells.get_mut(row * self.width + column) {
            *cell = value;
        }
    }

    /// Sets the distance for the first `row` characters of one text and
    /// the first `column` characters of the other.
    fn fill(&mut self, row: usize, column: usize, (cost, swap): (usize, Swap)) {
        let swapped = self
            .get(swap.row, swap.column)
            .saturating_add(row - swap.row)
            .saturating_add(column - swap.column)
            .saturating_sub(1);
        let best = self
            .get(row, column)
            .saturating_add(cost)
            .min(self.get(row + 1, column).saturating_add(1))
            .min(self.get(row, column + 1).saturating_add(1))
            .min(swapped);
        self.set(row + 1, column + 1, best);
    }
}
