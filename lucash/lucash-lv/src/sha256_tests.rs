use crate::sha256::{Sha256, hex};

fn digest(bytes: &[u8]) -> String {
    hex(bytes)
}

#[test]
fn the_hash_of_empty_text_is_the_fips_180_4_value() {
    assert_eq!(
        digest(b""),
        "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
    );
}

#[test]
fn the_hash_of_abc_is_the_fips_180_4_value() {
    assert_eq!(
        digest(b"abc"),
        "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
    );
}

#[test]
fn the_hash_of_the_448_bit_message_is_the_fips_180_4_value() {
    assert_eq!(
        digest(b"abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq"),
        "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1"
    );
}

#[test]
fn the_hash_of_a_million_a_is_the_fips_180_4_value() {
    assert_eq!(
        digest(&vec![b'a'; 1_000_000]),
        "cdc76e5c9914fb9281a1c7e284d73e67f1809a48a497200e046d39ccc7112cd0"
    );
}

#[test]
fn the_hash_is_the_same_when_the_bytes_come_in_parts() {
    let mut hasher = Sha256::new();
    for part in [
        &b"abcdbcdecdefdefg"[..],
        b"efghfghighijhijkijkljklmklmnlmno",
        b"mnopnopq",
    ] {
        hasher.update(part);
    }

    assert_eq!(
        hasher.finish_hex(),
        "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1"
    );
}

#[test]
fn a_message_of_55_56_and_64_bytes_pads_correctly() {
    assert_eq!(
        digest(&[b'a'; 55]),
        "9f4390f8d30c2dd92ec9f095b65e2b9ae9b0a925a5258e241c9f1e910f734318"
    );
    assert_eq!(
        digest(&[b'a'; 56]),
        "b35439a4ac6f0948b6d6f9e3c6af0f5f590ce20f1bde7090ef7970686ec6738a"
    );
    assert_eq!(
        digest(&[b'a'; 64]),
        "ffe054fe7ae0cb6dc65c3af9b61d5209f439851db43d0ba5997337df154668eb"
    );
}
