//! The bundle format: a payload of source files appended to a lucash binary
//! with a 64-byte trailer.
//!
//! All integers are little-endian. The payload is a `u32` file count, a
//! `u32` entry path length and entry path bytes, then each file in strictly
//! ascending path-byte order as a `u32` path length, path bytes, `u64`
//! content length, and content bytes. Readers reject out-of-order, duplicate,
//! or missing entry paths. The trailer is the 16-byte magic
//! `LUCASH_BUNDLE_V1`, a `u32` version, a `u64` payload length, the 32-byte
//! SHA-256 digest of the payload, and four reserved zero bytes that readers
//! require to be zero.

use std::fmt;

use crate::bundle_codec::{attached, decode};
use crate::sha256::Sha256;

/// The magic bytes that begin a bundle trailer.
pub const MAGIC: &[u8; 16] = b"LUCASH_BUNDLE_V1";
/// The trailer version written by this module.
pub const VERSION: u32 = 1;
/// The length of a bundle trailer in bytes.
pub const TRAILER_LEN: usize = 64;

/// One file stored in a bundle payload.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct File {
    /// The path of the file relative to the bundle root, using `/`.
    pub path: String,
    /// The contents of the file.
    pub content: Vec<u8>,
}

/// A bundle: an entry path and the files it needs.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Bundle {
    entry: String,
    files: Vec<File>,
}

/// Why a bundle cannot be built.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum InvalidBundle {
    /// A path is empty.
    EmptyPath,
    /// A path is absolute or starts with a Windows drive prefix (`X:`).
    AbsolutePath,
    /// A path has a `..` part.
    ParentPath,
    /// A path contains a backslash.
    BackslashPath,
    /// A path has an empty or `.` part, or a trailing `/`.
    NonCanonicalPath,
    /// A path contains a null byte.
    NulPath,
    /// Two files have the same path.
    DuplicatePath,
    /// The entry path is not one of the files.
    MissingEntry,
    /// The file count or a path length does not fit in the format.
    TooLarge,
}

/// A bundle whose trailer or payload is not valid.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Damaged;

impl Bundle {
    /// Builds a bundle from an entry path and files.
    ///
    /// Every path must be relative, use `/`, and have no empty, `.`, or
    /// `..` part, backslash, null byte, or drive prefix. The entry path must
    /// name one of the files, and file paths must be unique. The files are
    /// stored sorted by path bytes, so their input order does not matter.
    ///
    /// # Errors
    ///
    /// Returns `InvalidBundle` when a path is unsafe, a path is repeated,
    /// the entry is missing, or a length does not fit in the payload format.
    pub fn new(entry: &str, mut files: Vec<File>) -> Result<Self, InvalidBundle> {
        check_path(entry)?;
        if u32::try_from(entry.len()).is_err() || u32::try_from(files.len()).is_err() {
            return Err(InvalidBundle::TooLarge);
        }
        for file in &files {
            check_path(&file.path)?;
            if u32::try_from(file.path.len()).is_err() {
                return Err(InvalidBundle::TooLarge);
            }
        }
        files.sort_by(|left, right| left.path.as_bytes().cmp(right.path.as_bytes()));
        if files
            .windows(2)
            .any(|pair| matches!(pair, [left, right] if left.path == right.path))
        {
            return Err(InvalidBundle::DuplicatePath);
        }
        if !files.iter().any(|file| file.path == entry) {
            return Err(InvalidBundle::MissingEntry);
        }
        Ok(Self {
            entry: entry.to_owned(),
            files,
        })
    }

    /// Returns the entry path.
    pub fn entry(&self) -> &str {
        &self.entry
    }

    /// Returns the files, sorted by path bytes.
    pub fn files(&self) -> &[File] {
        &self.files
    }
}

impl fmt::Display for InvalidBundle {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        let message = match self {
            Self::EmptyPath => "a bundle path is empty",
            Self::AbsolutePath => "a bundle path is absolute or has a drive prefix",
            Self::ParentPath => "a bundle path has a `..` part",
            Self::BackslashPath => "a bundle path contains a backslash",
            Self::NonCanonicalPath => "a bundle path has an empty or `.` part",
            Self::NulPath => "a bundle path contains a null byte",
            Self::DuplicatePath => "two bundle files have the same path",
            Self::MissingEntry => "the entry path is not one of the bundle files",
            Self::TooLarge => "the bundle is too large for its format",
        };
        formatter.write_str(message)
    }
}

impl std::error::Error for InvalidBundle {}

impl fmt::Display for Damaged {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str("the bundle is damaged")
    }
}

impl std::error::Error for Damaged {}

/// Returns the payload of a bundle: the file count, the entry path, then
/// each file sorted by path bytes.
pub fn encode(bundle: &Bundle) -> Vec<u8> {
    let mut bytes = Vec::new();
    bytes.extend_from_slice(&width(bundle.files.len()).to_le_bytes());
    push_text(&mut bytes, &bundle.entry);
    for file in &bundle.files {
        push_text(&mut bytes, &file.path);
        bytes.extend_from_slice(&length(file.content.len()).to_le_bytes());
        bytes.extend_from_slice(&file.content);
    }
    bytes
}

/// Appends a bundle's payload and trailer to the bytes of a binary.
///
/// A trailer at the end of `binary` that passes validation is removed
/// first, even when its payload is malformed.
pub fn append(binary: &[u8], bundle: &Bundle) -> Vec<u8> {
    let plain = base(binary);
    let payload = encode(bundle);
    let mut bytes = Vec::with_capacity(plain.len() + payload.len() + TRAILER_LEN);
    bytes.extend_from_slice(plain);
    bytes.extend_from_slice(&payload);
    bytes.extend_from_slice(&trailer(&payload));
    bytes
}

/// Reads the bundle appended to the bytes of a binary.
///
/// Returns `None` when the bytes end without a bundle trailer, and
/// `Damaged` when a trailer is present but its version, length, checksum,
/// reserved bytes, or payload is not valid.
///
/// # Errors
///
/// Returns `Damaged` when a bundle trailer is present but cannot be trusted.
pub fn read(exe: &[u8]) -> Result<Option<Bundle>, Damaged> {
    let Some((_prefix, payload)) = attached(exe)? else {
        return Ok(None);
    };
    decode(payload).map_or(Err(Damaged), |bundle| Ok(Some(bundle)))
}

/// Returns the bytes of a binary without an appended bundle.
///
/// A binary with no bundle, or with a damaged trailer, is returned
/// unchanged. A trailer that passes validation is removed even when its
/// payload is malformed.
pub fn base(exe: &[u8]) -> &[u8] {
    match attached(exe) {
        Ok(Some((prefix, _payload))) => prefix,
        Ok(None) | Err(Damaged) => exe,
    }
}

/// Builds the 64-byte trailer for a payload: magic, version, payload
/// length, SHA-256 of the payload, and four reserved zero bytes.
fn trailer(payload: &[u8]) -> Vec<u8> {
    let mut hasher = Sha256::new();
    hasher.update(payload);
    let digest = hasher.finish();
    let mut trailer = Vec::with_capacity(TRAILER_LEN);
    trailer.extend_from_slice(MAGIC);
    trailer.extend_from_slice(&VERSION.to_le_bytes());
    trailer.extend_from_slice(&length(payload.len()).to_le_bytes());
    trailer.extend_from_slice(&digest);
    trailer.extend_from_slice(&[0; 4]);
    trailer
}

/// Checks that a bundle path is relative, uses `/`, and has no empty, `.`,
/// or `..` part, backslash, null byte, or drive prefix.
fn check_path(path: &str) -> Result<(), InvalidBundle> {
    if path.is_empty() {
        return Err(InvalidBundle::EmptyPath);
    }
    if path.contains('\\') {
        return Err(InvalidBundle::BackslashPath);
    }
    if path.contains('\0') {
        return Err(InvalidBundle::NulPath);
    }
    if path.starts_with('/') {
        return Err(InvalidBundle::AbsolutePath);
    }
    if has_drive_prefix(path) {
        return Err(InvalidBundle::AbsolutePath);
    }
    check_parts(path)
}

/// Returns true when the path starts with a Windows drive prefix (`X:`).
fn has_drive_prefix(path: &str) -> bool {
    let mut chars = path.chars();
    matches!(
        (chars.next(), chars.next()),
        (Some(letter), Some(':')) if letter.is_ascii_alphabetic()
    )
}

/// Checks that no path part is empty or `.` or `..`.
fn check_parts(path: &str) -> Result<(), InvalidBundle> {
    for part in path.split('/') {
        if part.is_empty() || part == "." {
            return Err(InvalidBundle::NonCanonicalPath);
        }
        if part == ".." {
            return Err(InvalidBundle::ParentPath);
        }
    }
    Ok(())
}

/// Writes a length-prefixed UTF-8 string into the payload bytes.
fn push_text(bytes: &mut Vec<u8>, text: &str) {
    bytes.extend_from_slice(&width(text.len()).to_le_bytes());
    bytes.extend_from_slice(text.as_bytes());
}

/// Returns a length that `Bundle::new` checked as a payload `u32` field.
fn width(len: usize) -> u32 {
    u32::try_from(len).unwrap_or(u32::MAX)
}

/// Returns a content length as a payload `u64` field.
fn length(len: usize) -> u64 {
    u64::try_from(len).unwrap_or(u64::MAX)
}
