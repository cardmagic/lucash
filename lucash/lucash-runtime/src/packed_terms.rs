//! Bounded structural transformations over generic de Bruijn expression rows.

use std::collections::HashMap;

use crate::packed_arena::PackedArena;

const NODE_CACHE: usize = 65_536;
const REWRITE_CACHE: usize = 32_768;

/// Variable, opaque leaf, or composite with three designated child fields.
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub enum Shape {
    /// First field is a de Bruijn variable index.
    Variable,
    /// All fields are caller-owned atomic payloads.
    Opaque,
    /// Child mask controls structural traversal; binder mask is a subset.
    Composite {
        /// Fields containing expression IDs.
        edges: u8,
        /// Fields under one additional binder.
        binders: u8,
    },
}

impl Shape {
    fn encoded(self) -> u32 {
        match self {
            Self::Variable => 0,
            Self::Opaque => 1,
            Self::Composite { edges, binders } => 2 + u32::from(edges) + (u32::from(binders) << 3),
        }
    }

    fn decoded(value: u32) -> Result<Self, String> {
        match value {
            0 => Ok(Self::Variable),
            1 => Ok(Self::Opaque),
            3..=65 => {
                let code = u8::try_from(value - 2).map_err(|_| "invalid shape")?;
                let edges = code & 7;
                let binders = code >> 3;
                if edges == 0 || (binders & !edges) != 0 {
                    return Err(String::from("invalid structural child mask"));
                }
                Ok(Self::Composite { edges, binders })
            }
            _ => Err(String::from("invalid structure shape")),
        }
    }
}

/// A row key with caller-defined numeric tag, payload fields, and schema.
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub struct TermKey {
    /// Caller-owned tag; never interpreted as a typing or proof rule.
    pub tag: u32,
    /// Three payload/edge fields.
    pub fields: [u32; 3],
    /// Declares edges and binder crossings.
    pub shape: Shape,
}

/// Immutable row with independently derived free depth and propagated flags.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct Term {
    /// Structure and payload.
    pub key: TermKey,
    /// Minimum enclosing binder depth.
    pub free_depth: u32,
    /// OR of caller-owned leaf flags.
    pub flags: u32,
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
enum Operation {
    Lift(u32),
    Substitute(u32),
}

/// Whether a caller-created immutable row receives an interning key.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum CacheAdmission {
    /// Admit the row's exact key.
    Cache,
    /// Keep only the immutable row, without a memo entry.
    Skip,
}

/// Whether a caller-owned completed rewrite key is already registered.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ExternalKey {
    /// A distinct key, absent from the current external memo epoch.
    New,
    /// An already registered key.
    Existing,
}

/// Packed generic term arena with bounded exact-key structural memoization.
#[derive(Debug)]
pub struct PackedTerms {
    records: PackedArena,
    generated: HashMap<TermKey, u32>,
    rewrites: HashMap<(u32, Operation, u32), (u32, u32)>,
    external_nodes: usize,
    external_rewrites: usize,
    node_epoch: u32,
    rewrite_epoch: u32,
}

impl PackedTerms {
    /// Construct a bounded arena, without changing shell state or reading files.
    pub fn new(maximum: usize) -> Result<Self, String> {
        Ok(Self {
            records: PackedArena::new(7, maximum)?,
            generated: HashMap::new(),
            rewrites: HashMap::new(),
            external_nodes: 0,
            external_rewrites: 0,
            node_epoch: 0,
            rewrite_epoch: 0,
        })
    }

    /// Number of immutable rows, including generated expressions.
    pub const fn len(&self) -> usize {
        self.records.len()
    }

    /// Whether no expression has been appended.
    pub const fn is_empty(&self) -> bool {
        self.records.is_empty()
    }

    /// Decode one validated row by exact ID.
    pub fn row(&self, id: u32) -> Result<Term, String> {
        let &[tag, first, second, third, layout, free_depth, flags] = self.records.row(id)? else {
            return Err(String::from("invalid structural row width"));
        };
        Ok(Term {
            key: TermKey {
                tag,
                fields: [first, second, third],
                shape: Shape::decoded(layout)?,
            },
            free_depth,
            flags,
        })
    }

    /// Append an input expression; duplicates still receive distinct source IDs.
    pub fn append(&mut self, key: TermKey, leaf_flags: u32) -> Result<u32, String> {
        let (free_depth, flags) = self.metadata(key, leaf_flags)?;
        let [first, second, third] = key.fields;
        self.records.append(
            0,
            &[
                key.tag,
                first,
                second,
                third,
                key.shape.encoded(),
                free_depth,
                flags,
            ],
        )
    }

    fn metadata(&self, key: TermKey, leaf_flags: u32) -> Result<(u32, u32), String> {
        match key.shape {
            Shape::Variable => {
                let [index, second, third] = key.fields;
                if second != 0 || third != 0 || leaf_flags != 0 {
                    return Err(String::from("invalid variable payload"));
                }
                Ok((index.checked_add(1).ok_or("binder index overflow")?, 0))
            }
            Shape::Opaque => Ok((0, leaf_flags)),
            Shape::Composite { edges, binders } => {
                self.composite_metadata(key.fields, [edges, binders], leaf_flags)
            }
        }
    }

    fn composite_metadata(
        &self,
        fields: [u32; 3],
        masks: [u8; 2],
        leaf_flags: u32,
    ) -> Result<(u32, u32), String> {
        let [edges, binders] = masks;
        if !(1..=7).contains(&edges) || (binders & !edges) != 0 || leaf_flags != 0 {
            return Err(String::from("invalid composite schema"));
        }
        let mut depth = 0;
        let mut flags = 0;
        for (field, child) in fields.into_iter().enumerate() {
            let bit = 1 << field;
            if edges & bit == 0 {
                continue;
            }
            let row = self.row(child)?;
            depth = depth.max(row.free_depth.saturating_sub(u32::from(binders & bit != 0)));
            flags |= row.flags;
        }
        Ok((depth, flags))
    }

    /// Total exact memo entries, including externally managed opaque keys.
    pub fn counts(&self) -> (usize, usize, u32, u32) {
        (
            self.generated_count(),
            self.rewrite_count(),
            self.node_epoch,
            self.rewrite_epoch,
        )
    }
    fn generated_count(&self) -> usize {
        self.generated.len() + self.external_nodes
    }
    fn rewrite_count(&self) -> usize {
        self.rewrites.len() + self.external_rewrites
    }
    fn clear_nodes(&mut self) {
        self.generated.clear();
        self.external_nodes = 0;
        self.node_epoch = self.node_epoch.wrapping_add(1);
    }
    fn clear_rewrites(&mut self) {
        self.rewrites.clear();
        self.external_rewrites = 0;
        self.rewrite_epoch = self.rewrite_epoch.wrapping_add(1);
    }

    /// Leave room for the next declaration without discarding immutable IDs.
    pub fn refresh(&mut self) {
        if self.generated_count() >= NODE_CACHE / 2 {
            self.clear_nodes();
        }
        if self.rewrite_count() >= REWRITE_CACHE / 2 {
            self.clear_rewrites();
        }
    }

    /// Append a caller-created row and account for an exact external intern key.
    /// Opaque keys are managed by the caller; structural keys are shared.
    pub fn generated_row(
        &mut self,
        key: TermKey,
        flags: u32,
        cache: CacheAdmission,
    ) -> Result<u32, String> {
        if cache == CacheAdmission::Cache
            && key.shape != Shape::Opaque
            && self.generated.contains_key(&key)
        {
            return Err(String::from("duplicate external structural intern key"));
        }
        let id = self.append(key, flags)?;
        if cache == CacheAdmission::Cache {
            self.remember_node(key, id)?;
        }
        Ok(id)
    }

    fn remember_node(&mut self, key: TermKey, id: u32) -> Result<(), String> {
        if self.generated_count() >= NODE_CACHE {
            self.clear_nodes();
        }
        if key.shape == Shape::Opaque {
            self.external_nodes += 1;
        } else {
            self.generated
                .try_reserve(1)
                .map_err(|_| "packed node cache allocation failed")?;
            self.generated.insert(key, id);
        }
        Ok(())
    }

    /// Account for caller-managed completed rewrites in the same cache budget.
    /// The epoch reports when the caller must discard its external keys.
    pub fn external_rewrite(&mut self, new_key: ExternalKey) {
        if self.rewrite_count() >= REWRITE_CACHE {
            self.clear_rewrites();
        }
        if new_key == ExternalKey::New {
            self.external_rewrites += 1;
        }
    }
    fn intern(&mut self, key: TermKey) -> Result<u32, String> {
        if let Some(id) = self.generated.get(&key) {
            return Ok(*id);
        }
        self.generated_row(key, 0, CacheAdmission::Cache)
    }
}
mod rewrite;
#[cfg(test)]
mod tests;
