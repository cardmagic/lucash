//! Native heap reporting for hosts that account for memory outside their allocator.

use std::collections::HashMap;

use super::PackedTerms;

const CONTROL_PADDING_BYTES: usize = 16;

/// Native heap held by one arena. Allocator overhead is not included.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct MemoryUsage {
    /// Exact reserved capacity of the immutable rows.
    pub row_bytes: usize,
    /// Estimate for the two memo tables, derived from their entry capacity.
    pub cache_bytes_estimate: usize,
}

impl MemoryUsage {
    /// Row capacity plus the cache estimate.
    pub const fn total(self) -> usize {
        self.row_bytes.saturating_add(self.cache_bytes_estimate)
    }
}

impl PackedTerms {
    /// Report the native heap that this arena holds now, in constant time.
    pub fn memory_usage(&self) -> MemoryUsage {
        MemoryUsage {
            row_bytes: self.records.row_capacity_bytes(),
            cache_bytes_estimate: table_bytes_estimate(&self.generated)
                .saturating_add(table_bytes_estimate(&self.rewrites)),
        }
    }
}

fn table_bytes_estimate<Key, Value>(table: &HashMap<Key, Value>) -> usize {
    if table.capacity() == 0 {
        return 0;
    }
    let buckets = table
        .capacity()
        .saturating_mul(8)
        .div_ceil(7)
        .next_power_of_two();
    buckets
        .saturating_mul(size_of::<(Key, Value)>() + 1)
        .saturating_add(CONTROL_PADDING_BYTES)
}

#[cfg(test)]
mod tests {
    use crate::packed_terms::{PackedTerms, Shape, TermKey};

    const ROW_BYTES: usize = 7 * size_of::<u32>();

    fn variable(index: u32) -> TermKey {
        TermKey {
            tag: 0,
            fields: [index, 0, 0],
            shape: Shape::Variable,
        }
    }

    #[test]
    fn row_bytes_equal_reserved_capacity_and_ignore_the_maximum() {
        let mut arena = PackedTerms::new(10_000).unwrap();
        assert_eq!(arena.memory_usage().total(), 0);
        arena.append(variable(0), 0).unwrap();
        assert_eq!(arena.memory_usage().row_bytes, 4096 * ROW_BYTES);
        for _ in 0..4096 {
            arena.append(variable(0), 0).unwrap();
        }
        assert_eq!(arena.memory_usage().row_bytes, 8192 * ROW_BYTES);
        assert_eq!(arena.memory_usage().cache_bytes_estimate, 0);
    }

    #[test]
    fn cache_estimate_covers_entries_and_survives_a_cache_clear() {
        let mut arena = PackedTerms::new(10).unwrap();
        let source = arena.append(variable(0), 0).unwrap();
        arena.lift(source, [0, 1], &mut 10).unwrap();
        let cached = arena.memory_usage();
        assert!(cached.cache_bytes_estimate >= size_of::<(TermKey, u32)>());
        arena.clear_nodes();
        assert_eq!(arena.memory_usage(), cached);
    }

    #[test]
    fn a_rejected_append_does_not_change_row_bytes() {
        let mut arena = PackedTerms::new(1).unwrap();
        arena.append(variable(0), 0).unwrap();
        let before = arena.memory_usage();
        assert!(arena.append(variable(1), 0).is_err());
        assert_eq!(arena.memory_usage(), before);
        assert_eq!(before.row_bytes, ROW_BYTES);
    }
}
