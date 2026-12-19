//! A Merkle tree prover for tests, after RFC 9162: the root, the
//! inclusion proof, and the consistency proof of a list of leaf hashes.

use crate::merkle::{Hash, empty_root, node_hash};

/// The largest power of 2 that is less than `size`, for `size > 1`.
fn split(size: usize) -> usize {
    let mut half = 1;
    while half * 2 < size {
        half *= 2;
    }
    half
}

/// MTH: the root of the leaf hashes.
pub fn root(leaves: &[Hash]) -> Hash {
    match leaves {
        [] => empty_root(),
        [leaf] => *leaf,
        _ => {
            let half = split(leaves.len());
            node_hash(&root(&leaves[..half]), &root(&leaves[half..]))
        }
    }
}

/// PATH: the inclusion proof of the leaf at `index`.
pub fn inclusion(index: usize, leaves: &[Hash]) -> Vec<Hash> {
    if leaves.len() <= 1 {
        return Vec::new();
    }
    let half = split(leaves.len());
    if index < half {
        let mut proof = inclusion(index, &leaves[..half]);
        proof.push(root(&leaves[half..]));
        proof
    } else {
        let mut proof = inclusion(index - half, &leaves[half..]);
        proof.push(root(&leaves[..half]));
        proof
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Start {
    Whole,
    Part,
}

/// PROOF: the consistency proof from the first `old` leaves to all of
/// them.
pub fn consistency(old: usize, leaves: &[Hash]) -> Vec<Hash> {
    if old == 0 || old == leaves.len() {
        return Vec::new();
    }
    subproof(old, leaves, Start::Whole)
}

fn subproof(old: usize, leaves: &[Hash], start: Start) -> Vec<Hash> {
    if old == leaves.len() {
        return match start {
            Start::Whole => Vec::new(),
            Start::Part => vec![root(leaves)],
        };
    }
    let half = split(leaves.len());
    if old <= half {
        let mut proof = subproof(old, &leaves[..half], start);
        proof.push(root(&leaves[half..]));
        proof
    } else {
        let mut proof = subproof(old - half, &leaves[half..], Start::Part);
        proof.push(root(&leaves[..half]));
        proof
    }
}
