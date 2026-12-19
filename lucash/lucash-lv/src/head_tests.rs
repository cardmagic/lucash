use ed25519_dalek::{Signer, SigningKey};

use crate::{
    head::{Head, SUM_KEY},
    json::Json,
    merkle::{from_hex, to_hex},
};

const ROOT: &str = "75f2c029f79f292edfd8643dfcf37bf2482792c6bba1ce3586804b44dbabf3b5";

/// Encodes bytes as base64, for the keys and signatures of the tests.
pub fn base64(bytes: &[u8]) -> String {
    const ALPHABET: &[u8] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
    let mut text = String::new();
    for chunk in bytes.chunks(3) {
        let mut group = [0_u8; 3];
        group[..chunk.len()].copy_from_slice(chunk);
        let bits = u32::from(group[0]) << 16 | u32::from(group[1]) << 8 | u32::from(group[2]);
        for index in 0..4 {
            if index <= chunk.len() {
                let sextet = usize::try_from((bits >> (18 - 6 * index)) & 63).unwrap();
                text.push(char::from(ALPHABET[sextet]));
            } else {
                text.push('=');
            }
        }
    }
    text
}

/// The signing key of the test log, and its public key in base64.
pub fn test_key() -> (SigningKey, String) {
    let signing = SigningKey::from_bytes(&[7; 32]);
    let public = base64(&signing.verifying_key().to_bytes());
    (signing, public)
}

/// Returns a head with a size and a root, signed with a key.
pub fn signed(signing: &SigningKey, size: u64, root: &str) -> Head {
    let message = format!("lucash-sum\n{size}\n{root}\n");
    Head {
        size,
        root: from_hex(root).unwrap(),
        signature: base64(&signing.sign(message.as_bytes()).to_bytes()),
    }
}

#[test]
fn a_head_signed_with_the_key_verifies() {
    let (signing, public) = test_key();
    let head = signed(&signing, 3, ROOT);

    assert_eq!(head.message(), format!("lucash-sum\n3\n{ROOT}\n"));
    assert_eq!(head.verify(&public), Ok(()));
}

#[test]
fn a_bad_signature_or_a_wrong_key_does_not_verify() {
    let (signing, public) = test_key();
    let other = signed(&SigningKey::from_bytes(&[9; 32]), 3, ROOT);
    let invalid = "the signature of the checksum log head is not valid";

    assert_eq!(other.verify(&public), Err(String::from(invalid)));
    let mut changed = signed(&signing, 3, ROOT);
    changed.size = 4;
    assert_eq!(changed.verify(&public), Err(String::from(invalid)));
    let wrong_key = base64(&SigningKey::from_bytes(&[9; 32]).verifying_key().to_bytes());
    assert_eq!(
        signed(&signing, 3, ROOT).verify(&wrong_key),
        Err(String::from(invalid))
    );
    let mut short = signed(&signing, 3, ROOT);
    short.signature = String::from("AAAA");
    assert_eq!(short.verify(&public), Err(String::from(invalid)));
}

#[test]
fn a_key_that_is_not_an_ed25519_public_key_is_an_error() {
    let (signing, _public) = test_key();

    assert_eq!(
        signed(&signing, 3, ROOT).verify("AAAA"),
        Err(String::from(
            "the key of the checksum log is not an Ed25519 public key"
        ))
    );
}

#[test]
fn the_compiled_in_key_of_sum_lucash_org_is_a_public_key() {
    let (signing, _public) = test_key();

    assert_eq!(
        signed(&signing, 3, ROOT).verify(SUM_KEY),
        Err(String::from(
            "the signature of the checksum log head is not valid"
        ))
    );
}

#[test]
fn a_head_reads_from_json_and_writes_the_same_json() {
    let (signing, _public) = test_key();
    let head = signed(&signing, 3, ROOT);
    let json = format!(
        "{{\"size\":3,\"root\":\"{ROOT}\",\"signature\":\"{}\"}}",
        head.signature
    );

    assert_eq!(
        Head::from_json(&Json::parse(&json).unwrap()),
        Ok(head.clone())
    );
    assert_eq!(head.to_json(), json);
    assert_eq!(to_hex(&head.root), ROOT);
}

#[test]
fn a_head_without_its_fields_is_an_error() {
    for json in [
        "{}",
        "{\"size\":3,\"root\":\"ab\",\"signature\":\"x\"}",
        "{\"size\":-3,\"root\":\"ab\",\"signature\":\"x\"}",
        &format!("{{\"size\":3,\"root\":\"{ROOT}\"}}"),
    ] {
        assert_eq!(
            Head::from_json(&Json::parse(json).unwrap()),
            Err(String::from(
                "the checksum log gave a head without size, root, and signature"
            )),
            "{json}"
        );
    }
}
