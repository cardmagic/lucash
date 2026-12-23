//! Admission of immutable generated identities after fallible cache reservation.

use super::{CacheAdmission, NODE_CACHE, PackedTerms, Shape, TermKey};
use std::collections::HashMap;

impl PackedTerms {
    /// Append a caller-created row and account for an exact external intern key.
    /// Opaque keys are managed by the caller; structural keys are shared.
    pub fn generated_row(
        &mut self,
        key: TermKey,
        flags: u32,
        cache: CacheAdmission,
    ) -> Result<u32, String> {
        self.generated_row_with_reserve((key, flags), cache, |generated| {
            generated
                .try_reserve(1)
                .map_err(|_| String::from("packed node cache allocation failed"))
        })
    }

    fn generated_row_with_reserve(
        &mut self,
        row: (TermKey, u32),
        cache: CacheAdmission,
        reserve: impl FnOnce(&mut HashMap<TermKey, u32>) -> Result<(), String>,
    ) -> Result<u32, String> {
        let (key, flags) = row;
        if cache == CacheAdmission::Cache && key.shape != Shape::Opaque {
            if self.generated.contains_key(&key) {
                return Err(String::from("duplicate external structural intern key"));
            }
            reserve(&mut self.generated)?;
        }
        let id = self.append(key, flags)?;
        if cache == CacheAdmission::Cache {
            self.remember_node(key, id);
        }
        Ok(id)
    }

    fn remember_node(&mut self, key: TermKey, id: u32) {
        if self.generated_count() >= NODE_CACHE {
            self.clear_nodes();
        }
        if key.shape == Shape::Opaque {
            self.external_nodes += 1;
        } else {
            self.generated.insert(key, id);
        }
    }

    pub(super) fn intern(&mut self, key: TermKey) -> Result<u32, String> {
        if let Some(id) = self.generated.get(&key) {
            return Ok(*id);
        }
        self.generated_row(key, 0, CacheAdmission::Cache)
    }
}

#[cfg(test)]
mod tests {
    use super::{CacheAdmission, NODE_CACHE, PackedTerms, Shape, TermKey};

    fn variable(index: u32) -> TermKey {
        TermKey {
            tag: 0,
            fields: [index, 0, 0],
            shape: Shape::Variable,
        }
    }

    #[test]
    fn failed_reservation_at_saturation_keeps_ids_and_memo_epoch() {
        let mut arena = PackedTerms::new(3).unwrap();
        let original = arena.intern(variable(0)).unwrap();
        arena.external_nodes = NODE_CACHE - 1;
        let counts = arena.counts();
        let result =
            arena.generated_row_with_reserve((variable(1), 0), CacheAdmission::Cache, |_| {
                Err(String::from("injected cache reservation failure"))
            });
        assert_eq!(
            result,
            Err(String::from("injected cache reservation failure"))
        );
        assert_eq!(arena.counts(), counts);
        assert_eq!(arena.len(), 1);
        assert_eq!(arena.intern(variable(0)), Ok(original));
        assert_eq!(arena.intern(variable(1)), Ok(1));
        assert_eq!(arena.counts(), (1, 0, 1, 0));
    }

    #[test]
    fn rejected_row_does_not_clear_saturated_cache() {
        let mut arena = PackedTerms::new(1).unwrap();
        let original = arena.intern(variable(0)).unwrap();
        arena.external_nodes = NODE_CACHE - 1;
        let counts = arena.counts();
        assert!(arena.intern(variable(1)).is_err());
        assert_eq!(arena.counts(), counts);
        assert_eq!(arena.len(), 1);
        assert_eq!(arena.intern(variable(0)), Ok(original));
    }
}
