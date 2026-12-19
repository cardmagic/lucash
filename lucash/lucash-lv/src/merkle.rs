//! Merkle tree hashes and proofs of RFC 9162, for the checksum log.

use std::fmt::Write as _;

use crate::sha256::Sha256;

/// A SHA-256 hash.
pub type Hash = [u8; 32];

/// The root of the empty tree: the SHA-256 of no bytes.
pub fn empty_root() -> Hash {
    Sha256::new().finish()
}

/// The hash of a leaf: SHA-256 of a 0x00 byte and the leaf data.
pub fn leaf_hash(data: &[u8]) -> Hash {
    let mut hasher = Sha256::new();
    hasher.update(&[0]);
    hasher.update(data);
    hasher.finish()
}

/// The hash of a node: SHA-256 of a 0x01 byte and the two child hashes.
pub fn node_hash(left: &Hash, right: &Hash) -> Hash {
    let mut hasher = Sha256::new();
    hasher.update(&[1]);
    hasher.update(left);
    hasher.update(right);
    hasher.finish()
}

/// The proof that the leaf at `index` is in the tree of `size` leaves.
#[derive(Clone, Copy, Debug)]
pub struct Inclusion<'proof> {
    /// The index of the leaf.
    pub index: u64,
    /// The count of leaves in the tree.
    pub size: u64,
    /// The hashes of the proof.
    pub proof: &'proof [Hash],
}

/// The proof that the tree of `old` leaves is the start of the tree of
/// `new` leaves.
#[derive(Clone, Copy, Debug)]
pub struct Consistency<'proof> {
    /// The count of leaves in the old tree.
    pub old: u64,
    /// The count of leaves in the new tree.
    pub new: u64,
    /// The hashes of the proof.
    pub proof: &'proof [Hash],
}

impl Inclusion<'_> {
    /// Verifies the proof for a leaf hash and the root of the tree, as
    /// RFC 9162 section 2.1.3.2 gives it.
    pub fn verify(&self, leaf: &Hash, root: &Hash) -> bool {
        verify_inclusion(self, leaf, root)
    }
}

impl Consistency<'_> {
    /// Verifies the proof for the roots of the two trees, as RFC 9162
    /// section 2.1.4.2 gives it.
    ///
    /// Two trees of the same size must have the same root and an empty
    /// proof.
    pub fn verify(&self, old_root: &Hash, new_root: &Hash) -> bool {
        verify_consistency(self, old_root, new_root)
    }
}

fn verify_inclusion(inclusion: &Inclusion<'_>, leaf: &Hash, root: &Hash) -> bool {
    let Inclusion { index, size, proof } = *inclusion;
    if index >= size {
        return false;
    }
    let (mut node, mut last) = (index, size - 1);
    let mut hash = *leaf;
    for sibling in proof {
        if last == 0 {
            return false;
        }
        if node & 1 == 1 || node == last {
            hash = node_hash(sibling, &hash);
            (node, last) = to_odd(node, last);
        } else {
            hash = node_hash(&hash, sibling);
        }
        (node, last) = (node >> 1, last >> 1);
    }
    last == 0 && hash == *root
}

fn verify_consistency(consistency: &Consistency<'_>, old_root: &Hash, new_root: &Hash) -> bool {
    let Consistency { old, new, proof } = *consistency;
    if old == 0 || old >= new {
        return old <= new && proof.is_empty() && (old == 0 || old_root == new_root);
    }
    let mut path = proof.to_vec();
    if old.is_power_of_two() {
        path.insert(0, *old_root);
    }
    let Some((first, rest)) = path.split_first() else {
        return false;
    };
    let (mut node, mut last) = to_even(old - 1, new - 1);
    let (mut old_hash, mut new_hash) = (*first, *first);
    for value in rest {
        if last == 0 {
            return false;
        }
        if node & 1 == 1 || node == last {
            old_hash = node_hash(value, &old_hash);
            new_hash = node_hash(value, &new_hash);
            (node, last) = to_odd(node, last);
        } else {
            new_hash = node_hash(&new_hash, value);
        }
        (node, last) = (node >> 1, last >> 1);
    }
    last == 0 && old_hash == *old_root && new_hash == *new_root
}

/// Shifts both numbers right until the first is odd or 0.
const fn to_odd(mut node: u64, mut last: u64) -> (u64, u64) {
    while node & 1 == 0 && node != 0 {
        node >>= 1;
        last >>= 1;
    }
    (node, last)
}

/// Shifts both numbers right until the first is even.
const fn to_even(mut node: u64, mut last: u64) -> (u64, u64) {
    while node & 1 == 1 {
        node >>= 1;
        last >>= 1;
    }
    (node, last)
}

/// Reads 64 lowercase hex digits.
pub fn from_hex(text: &str) -> Option<Hash> {
    if text.len() != 64 {
        return None;
    }
    let mut hash = [0; 32];
    for (byte, pair) in hash.iter_mut().zip(text.as_bytes().as_chunks::<2>().0) {
        *byte = digit(pair[0])? * 16 + digit(pair[1])?;
    }
    Some(hash)
}

const fn digit(character: u8) -> Option<u8> {
    match character {
        b'0'..=b'9' => Some(character - b'0'),
        b'a'..=b'f' => Some(character - b'a' + 10),
        _ => None,
    }
}

/// Writes 64 lowercase hex digits.
pub fn to_hex(hash: &Hash) -> String {
    hash.iter()
        .fold(String::with_capacity(64), |mut text, byte| {
            let _ = write!(text, "{byte:02x}");
            text
        })
}
