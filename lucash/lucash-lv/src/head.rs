//! The signed tree head of the checksum log.

use ed25519_dalek::{Signature, VerifyingKey};

use crate::{
    base64,
    json::Json,
    merkle::{Hash, from_hex, to_hex},
};

const NOT_A_HEAD: &str = "the checksum log gave a head without size, root, and signature";

/// The public key of the checksum log at `https://sum.lucash.org`: the raw
/// 32 bytes of an Ed25519 key, in base64.
pub const SUM_KEY: &str = "Zq+Xf6vphvOf8V7N7gd/xo2mt91NgTJ2d4ARq5qSCfg=";

/// A signed tree head: the size and the root of the log, and the
/// signature of the log over them.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Head {
    /// The count of records in the log.
    pub size: u64,
    /// The Merkle root of the records.
    pub root: Hash,
    /// The Ed25519 signature of the message, in base64.
    pub signature: String,
}

impl Head {
    /// Reads a head from its JSON object.
    pub fn from_json(json: &Json) -> Result<Self, String> {
        let size = json.get("size").and_then(Json::as_u64);
        let root = json.get("root").and_then(Json::as_str).and_then(from_hex);
        let signature = json.get("signature").and_then(Json::as_str);
        let (Some(size), Some(root), Some(signature)) = (size, root, signature) else {
            return Err(String::from(NOT_A_HEAD));
        };
        Ok(Self {
            size,
            root,
            signature: signature.to_owned(),
        })
    }

    /// Returns the message that the log signs:
    /// `lucash-sum\n{size}\n{root as lowercase hex}\n`.
    pub fn message(&self) -> String {
        format!("lucash-sum\n{}\n{}\n", self.size, to_hex(&self.root))
    }

    /// Verifies the signature with a public key: the raw 32 bytes of an
    /// Ed25519 key, in base64. The check is strict, so a second form of a
    /// valid signature fails too.
    pub fn verify(&self, key: &str) -> Result<(), String> {
        let key = base64::decode(key)
            .and_then(|bytes| <[u8; 32]>::try_from(bytes).ok())
            .and_then(|bytes| VerifyingKey::from_bytes(&bytes).ok())
            .ok_or("the key of the checksum log is not an Ed25519 public key")?;
        let invalid = || String::from("the signature of the checksum log head is not valid");
        let signature = base64::decode(&self.signature)
            .and_then(|bytes| <[u8; 64]>::try_from(bytes).ok())
            .map(|bytes| Signature::from_bytes(&bytes))
            .ok_or_else(invalid)?;
        key.verify_strict(self.message().as_bytes(), &signature)
            .map_err(|_error| invalid())
    }

    /// Returns the head as JSON text.
    pub fn to_json(&self) -> String {
        format!(
            "{{\"size\":{},\"root\":\"{}\",\"signature\":\"{}\"}}",
            self.size,
            to_hex(&self.root),
            self.signature
        )
    }
}
