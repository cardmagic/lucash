//! Fixed-width, immutable unsigned records with dense, exact row identities.

/// Maximum fields per packed arena row.
pub const MAX_WIDTH: usize = 16;
const MAX_ROWS: usize = 100_000_000;
const MAX_BYTES: usize = if cfg!(target_pointer_width = "64") {
    2_147_483_648
} else {
    67_108_864
};
const GROW_ROWS: usize = 4096;

/// A bounded packed arena. A caller specifies which fields are DAG edges;
/// every specified edge must point to an already appended row.
#[derive(Debug)]
pub struct PackedArena {
    width: usize,
    maximum: usize,
    words: Vec<u32>,
}

impl PackedArena {
    /// Creates an empty arena without allocating its maximum up front.
    pub fn new(width: usize, maximum: usize) -> Result<Self, String> {
        if !(1..=MAX_WIDTH).contains(&width) || !(1..=MAX_ROWS).contains(&maximum) {
            return Err(String::from("invalid packed arena width or row limit"));
        }
        if maximum > MAX_BYTES / (width * size_of::<u32>()) {
            return Err(String::from("packed arena exceeds memory limit"));
        }
        Ok(Self {
            width,
            maximum,
            words: Vec::new(),
        })
    }

    /// Number of immutable rows already appended.
    pub const fn len(&self) -> usize {
        self.words.len() / self.width
    }

    /// Whether no row has been appended yet.
    pub const fn is_empty(&self) -> bool {
        self.words.is_empty()
    }

    /// Heap bytes reserved for rows: the exact capacity, without allocator overhead.
    pub const fn row_capacity_bytes(&self) -> usize {
        self.words.capacity() * size_of::<u32>()
    }

    /// Append one exact row and return its ID. A rejected append changes nothing.
    pub fn append(&mut self, edges: u32, row: &[u32]) -> Result<u32, String> {
        let index = self.len();
        if index >= self.maximum {
            return Err(String::from("packed arena row limit exceeded"));
        }
        if row.len() != self.width || (edges >> self.width) != 0 {
            return Err(String::from("invalid packed row width or edge mask"));
        }
        let id = u32::try_from(index).map_err(|_| "packed row ID overflow")?;
        if row
            .iter()
            .enumerate()
            .any(|(field, value)| (edges & (1 << field)) != 0 && *value >= id)
        {
            return Err(String::from("packed DAG edge is not a prior row"));
        }
        self.reserve_row()?;
        self.words.extend_from_slice(row);
        Ok(id)
    }

    /// Fold previous two-word records by max-depth and bitwise OR, optionally
    /// decrementing depth along each marked child edge. Append the result.
    pub fn fold(
        &mut self,
        masks: [u32; 2],
        seed: [u32; 2],
        children: &[u32],
    ) -> Result<(u32, u32, u32), String> {
        let [edges, binders] = masks;
        let [mut depth, mut flags] = seed;
        if self.width != 2
            || children.len() > MAX_WIDTH
            || edges >> children.len() != 0
            || (binders & !edges) != 0
        {
            return Err(String::from("invalid packed fold schema"));
        }
        for (field, child) in children.iter().enumerate() {
            let bit = 1 << field;
            if edges & bit == 0 {
                continue;
            }
            let &[child_depth, child_flags] = self.row(*child)? else {
                return Err(String::from("packed fold requires two-word records"));
            };
            depth = depth.max(child_depth.saturating_sub(u32::from(binders & bit != 0)));
            flags |= child_flags;
        }
        let id = self.append(0, &[depth, flags])?;
        Ok((id, depth, flags))
    }

    fn reserve_row(&mut self) -> Result<(), String> {
        if self.words.capacity() - self.words.len() < self.width {
            let current_rows = self.words.capacity() / self.width;
            let rows = GROW_ROWS.max(current_rows).min(self.maximum - self.len());
            self.words
                .try_reserve_exact(rows * self.width)
                .map_err(|_| "packed arena allocation failed")?;
        }
        Ok(())
    }

    /// Borrow an exact immutable row. Invalid IDs cannot alias another row.
    pub fn row(&self, index: u32) -> Result<&[u32], String> {
        let index = usize::try_from(index).map_err(|_| "invalid packed row ID")?;
        if index >= self.len() {
            return Err(String::from("packed row ID out of range"));
        }
        let start = index * self.width;
        self.words
            .get(start..start + self.width)
            .ok_or_else(|| String::from("packed row storage out of range"))
    }

    /// Reads one exact field, rejecting an invalid row or column.
    pub fn get(&self, index: u32, field: usize) -> Result<u32, String> {
        self.row(index)?
            .get(field)
            .copied()
            .ok_or_else(|| String::from("packed field out of range"))
    }
}

#[cfg(test)]
mod tests {
    use super::PackedArena;

    #[test]
    fn records_have_exact_dense_ids_and_bound_checked_edges() {
        let mut arena = PackedArena::new(3, 3).unwrap();
        assert_eq!(arena.append(0, &[1, u32::MAX, 0]), Ok(0));
        assert!(arena.append(2, &[2, 1, 0]).is_err());
        assert_eq!(arena.len(), 1);
        assert_eq!(arena.append(2, &[2, 0, 4]), Ok(1));
        assert_eq!(arena.append(6, &[3, 1, 0]), Ok(2));
        assert!(arena.append(0, &[5, 1, 1]).is_err());
        assert_eq!(arena.row(0), Ok(&[1, u32::MAX, 0][..]));
        assert_eq!(arena.get(2, 1), Ok(1));
    }

    #[test]
    fn reads_reject_invalid_ids_and_columns() {
        let mut arena = PackedArena::new(3, 1).unwrap();
        arena.append(0, &[1, 2, 3]).unwrap();
        assert!(arena.get(1, 0).is_err());
        assert!(arena.get(0, 3).is_err());
    }

    #[test]
    fn folding_checks_schema_and_derives_exact_fields() {
        let mut arena = PackedArena::new(2, 4).unwrap();
        assert_eq!(arena.fold([0, 0], [2, 4], &[]), Ok((0, 2, 4)));
        assert_eq!(arena.fold([0, 0], [1, 8], &[]), Ok((1, 1, 8)));
        assert_eq!(arena.fold([3, 1], [0, 0], &[0, 1]), Ok((2, 1, 12)));
        assert!(arena.fold([1, 0], [0, 0], &[3]).is_err());
        assert!(arena.fold([1, 2], [0, 0], &[0, 1]).is_err());
        assert_eq!(arena.len(), 3);
    }

    #[test]
    fn malformed_rows_and_limits_fail_closed() {
        assert!(PackedArena::new(0, 1).is_err());
        assert!(PackedArena::new(17, 1).is_err());
        assert!(PackedArena::new(1, 0).is_err());
        assert!(PackedArena::new(16, 100_000_000).is_err());
        let mut arena = PackedArena::new(1, 1).unwrap();
        assert!(arena.append(2, &[0]).is_err());
        assert!(arena.append(0, &[]).is_err());
        assert!(arena.append(1, &[0]).is_err());
        assert!(arena.is_empty());
    }
}
