use crate::{
    json::Json,
    merkle::{Consistency, Hash, Inclusion, from_hex, leaf_hash, to_hex},
    test_log, tree,
    tree_tests::write_files,
};

/// The test vectors of the checksum log Worker.
fn vectors() -> Json {
    Json::parse(include_str!("../testdata/sum_vectors.json")).unwrap()
}

fn list<'json>(json: &'json Json, name: &str) -> &'json [Json] {
    json.get(name).and_then(Json::as_list).unwrap()
}

fn text<'json>(json: &'json Json, name: &str) -> &'json str {
    json.get(name).and_then(Json::as_str).unwrap()
}

fn number(json: &Json, name: &str) -> u64 {
    json.get(name).and_then(Json::as_u64).unwrap()
}

fn hashes(json: &Json, name: &str) -> Vec<Hash> {
    list(json, name)
        .iter()
        .map(|value| from_hex(value.as_str().unwrap()).unwrap())
        .collect()
}

fn leaves(vectors: &Json) -> Vec<Hash> {
    list(vectors, "records")
        .iter()
        .map(|record| from_hex(text(record, "leafHash")).unwrap())
        .collect()
}

/// The root of each tree size, by size.
fn roots(vectors: &Json) -> Vec<Hash> {
    list(vectors, "roots")
        .iter()
        .map(|entry| from_hex(text(entry, "root")).unwrap())
        .collect()
}

#[test]
fn each_leaf_hash_is_sha256_of_a_zero_byte_and_the_record_line() {
    for record in list(&vectors(), "records") {
        let line = format!(
            "{} {} {}\n",
            text(record, "module"),
            text(record, "version"),
            text(record, "hash")
        );

        assert_eq!(line, text(record, "leaf"));
        assert_eq!(
            to_hex(&leaf_hash(line.as_bytes())),
            text(record, "leafHash")
        );
    }
}

#[test]
fn the_root_of_each_size_is_the_vector_root() {
    let vectors = vectors();
    let leaves = leaves(&vectors);
    for entry in list(&vectors, "roots") {
        let size = usize::try_from(number(entry, "size")).unwrap();

        assert_eq!(
            to_hex(&test_log::root(&leaves[..size])),
            text(entry, "root")
        );
    }
    assert_eq!(to_hex(&test_log::root(&leaves)), text(&vectors, "root"));
}

#[test]
fn each_inclusion_proof_verifies_and_the_prover_makes_it() {
    let vectors = vectors();
    let leaves = leaves(&vectors);
    let roots = roots(&vectors);
    for entry in list(&vectors, "inclusion") {
        let (index, size) = (number(entry, "index"), number(entry, "size"));
        let proof = hashes(entry, "proof");
        let (at, count) = (
            usize::try_from(index).unwrap(),
            usize::try_from(size).unwrap(),
        );

        assert!(
            Inclusion {
                index,
                size,
                proof: &proof
            }
            .verify(&leaves[at], &roots[count])
        );
        assert_eq!(test_log::inclusion(at, &leaves[..count]), proof);
        let other = (at + 1) % leaves.len();
        assert!(
            !Inclusion {
                index,
                size,
                proof: &proof
            }
            .verify(&leaves[other], &roots[count])
        );
        let mut longer = proof;
        longer.push(leaves[0]);
        assert!(
            !Inclusion {
                index,
                size,
                proof: &longer
            }
            .verify(&leaves[at], &roots[count])
        );
    }
}

#[test]
fn each_consistency_proof_verifies_and_the_prover_makes_it() {
    let vectors = vectors();
    let leaves = leaves(&vectors);
    let roots = roots(&vectors);
    for entry in list(&vectors, "consistency") {
        let (old, new) = (number(entry, "old"), number(entry, "new"));
        let proof = hashes(entry, "proof");
        let (first, second) = (usize::try_from(old).unwrap(), usize::try_from(new).unwrap());
        let pair = (&roots[first], &roots[second]);

        assert!(
            Consistency {
                old,
                new,
                proof: &proof
            }
            .verify(pair.0, pair.1),
            "{old} {new}"
        );
        assert_eq!(test_log::consistency(first, &leaves[..second]), proof);
        let wrong = (&roots[0], &roots[second]);
        assert!(
            !Consistency {
                old,
                new,
                proof: &proof
            }
            .verify(wrong.0, wrong.1),
            "{old} {new}"
        );
    }
}

/// Verifies a consistency proof between two sizes of the vector tree.
fn consistent(old: u64, new: u64, proof: &[Hash], roots: &[Hash]) -> bool {
    let (first, second) = (usize::try_from(old).unwrap(), usize::try_from(new).unwrap());
    Consistency { old, new, proof }.verify(&roots[first], &roots[second])
}

#[test]
fn proofs_with_bad_sizes_do_not_verify() {
    let vectors = vectors();
    let leaves = leaves(&vectors);
    let roots = roots(&vectors);
    let inclusion = Inclusion {
        index: 5,
        size: 5,
        proof: &[],
    };

    assert!(!inclusion.verify(&leaves[4], &roots[5]));
    assert!(!consistent(3, 2, &[], &roots));
    assert!(!consistent(1, 2, &[], &roots));
    assert!(consistent(0, 3, &[], &roots));
    assert!(
        !Consistency {
            old: 2,
            new: 2,
            proof: &[]
        }
        .verify(&roots[1], &roots[2])
    );
    let mut proof = hashes(&list(&vectors, "consistency")[3], "proof");
    proof.push(leaves[0]);
    assert!(!consistent(1, 3, &proof, &roots));
}

#[test]
fn hex_text_of_a_hash_has_64_lowercase_digits() {
    assert_eq!(from_hex("ab"), None);
    assert_eq!(from_hex(&"g".repeat(64)), None);
    assert_eq!(from_hex(&"AB".repeat(32)), None);
    assert_eq!(
        from_hex(&"ab".repeat(32)).map(|hash| to_hex(&hash)),
        Some("ab".repeat(32))
    );
}

#[test]
fn the_tree_hash_of_the_worker_vector_is_its_value() {
    let vectors = vectors();
    let tree_hash = vectors.get("treeHash").unwrap();
    let Json::Object(files) = tree_hash.get("files").unwrap() else {
        unreachable!("the files are an object");
    };
    let root = tempfile::tempdir().unwrap();
    for (path, contents) in files {
        write_files(root.path(), &[(path, contents.as_str().unwrap())]);
    }

    assert_eq!(tree::hash(root.path()).unwrap(), text(tree_hash, "hash"));
    assert_eq!(
        text(tree_hash, "hash"),
        "sha256:34d806eeb83116c43b85b8917fe8dbaa93c96377304c366ef20de94960c48485"
    );
}
