//! Reading a bundle's trailer and payload from the end of a binary.

use crate::bundle::{Bundle, Damaged, File, MAGIC, TRAILER_LEN, VERSION};
use crate::sha256::Sha256;

/// The base bytes and payload of a valid bundle at the end of a binary.
type Parts<'bytes> = (&'bytes [u8], &'bytes [u8]);

/// Returns `(base, payload)` for the valid bundle at the end of the bytes.
/// Returns `Ok(None)` when the bytes do not end with the trailer magic, and
/// `Err(Damaged)` when the magic matches but the trailer is not valid.
pub fn attached(exe: &[u8]) -> Result<Option<Parts<'_>>, Damaged> {
    let Some(tail) = exe.rchunks_exact(TRAILER_LEN).next() else {
        return Ok(None);
    };
    let mut reader = Reader::new(tail);
    let magic = reader.take(MAGIC.len()).ok_or(Damaged)?;
    if magic != MAGIC.as_slice() {
        return Ok(None);
    }
    let version = reader.u32().ok_or(Damaged)?;
    let payload_len = reader.u64().ok_or(Damaged)?;
    let digest = reader.take(32).ok_or(Damaged)?;
    let reserved = reader.take(4).ok_or(Damaged)?;
    if version != VERSION || reserved.iter().any(|byte| *byte != 0) {
        return Err(Damaged);
    }
    let payload_len = usize::try_from(payload_len).map_err(|_| Damaged)?;
    let end = payload_len.checked_add(TRAILER_LEN).ok_or(Damaged)?;
    if end > exe.len() {
        return Err(Damaged);
    }
    let (prefix, rest) = exe.split_at(exe.len() - end);
    let (payload, _trailer) = rest.split_at(payload_len);
    let mut hasher = Sha256::new();
    hasher.update(payload);
    if hasher.finish().as_slice() != digest {
        return Err(Damaged);
    }
    Ok(Some((prefix, payload)))
}

/// Decodes a payload into a bundle, returning `None` for any malformed,
/// out-of-order, or unsafe payload.
pub fn decode(payload: &[u8]) -> Option<Bundle> {
    let mut reader = Reader::new(payload);
    let count = usize::try_from(reader.u32()?).ok()?;
    let entry_len = usize::try_from(reader.u32()?).ok()?;
    let entry = reader.text(entry_len)?;
    let mut files: Vec<File> = Vec::new();
    for _ in 0..count {
        let path_len = usize::try_from(reader.u32()?).ok()?;
        let path = reader.text(path_len)?;
        if files
            .last()
            .is_some_and(|last| last.path.as_str() >= path.as_str())
        {
            return None;
        }
        let content_len = usize::try_from(reader.u64()?).ok()?;
        let content = reader.take(content_len)?.to_vec();
        files.push(File { path, content });
    }
    if !reader.is_empty() {
        return None;
    }
    Bundle::new(&entry, files).ok()
}

/// A position inside a byte slice that reads little-endian fields without
/// indexing or panicking.
struct Reader<'bytes> {
    bytes: &'bytes [u8],
}

impl<'bytes> Reader<'bytes> {
    /// Starts reading at the beginning of the bytes.
    const fn new(bytes: &'bytes [u8]) -> Self {
        Self { bytes }
    }

    /// Takes the next `count` bytes, or returns `None` when fewer remain.
    const fn take(&mut self, count: usize) -> Option<&'bytes [u8]> {
        if self.bytes.len() < count {
            return None;
        }
        let (head, rest) = self.bytes.split_at(count);
        self.bytes = rest;
        Some(head)
    }

    /// Reads a little-endian `u32`.
    fn u32(&mut self) -> Option<u32> {
        let bytes: [u8; 4] = self.take(4)?.try_into().ok()?;
        Some(u32::from_le_bytes(bytes))
    }

    /// Reads a little-endian `u64`.
    fn u64(&mut self) -> Option<u64> {
        let bytes: [u8; 8] = self.take(8)?.try_into().ok()?;
        Some(u64::from_le_bytes(bytes))
    }

    /// Reads a UTF-8 string of `length` bytes.
    fn text(&mut self, length: usize) -> Option<String> {
        let bytes = self.take(length)?;
        std::str::from_utf8(bytes).ok().map(ToOwned::to_owned)
    }

    /// Returns true when every byte has been read.
    const fn is_empty(&self) -> bool {
        self.bytes.is_empty()
    }
}
