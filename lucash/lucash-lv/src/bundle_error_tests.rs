use crate::bundle::{
    Bundle, Damaged, File, InvalidBundle, MAGIC, TRAILER_LEN, VERSION, append, base, encode, read,
};
use crate::sha256::Sha256;

const PLAIN: &[u8] = b"lucash binary";

fn sample() -> Bundle {
    Bundle::new(
        "main.lsh",
        vec![File {
            path: "main.lsh".to_owned(),
            content: b"main\n".to_vec(),
        }],
    )
    .unwrap()
}

fn appended() -> Vec<u8> {
    append(PLAIN, &sample())
}

fn with_trailer(payload: &[u8]) -> Vec<u8> {
    let mut bytes = PLAIN.to_vec();
    bytes.extend_from_slice(payload);
    let mut hasher = Sha256::new();
    hasher.update(payload);
    let digest = hasher.finish();
    bytes.extend_from_slice(MAGIC);
    bytes.extend_from_slice(&VERSION.to_le_bytes());
    bytes.extend_from_slice(&u64::try_from(payload.len()).unwrap().to_le_bytes());
    bytes.extend_from_slice(&digest);
    bytes.extend_from_slice(&[0; 4]);
    bytes
}

fn payload_with_files(entry: &[u8], files: &[(&[u8], &[u8])]) -> Vec<u8> {
    let mut payload = u32::try_from(files.len()).unwrap().to_le_bytes().to_vec();
    payload.extend_from_slice(&u32::try_from(entry.len()).unwrap().to_le_bytes());
    payload.extend_from_slice(entry);
    for &(path, content) in files {
        payload.extend_from_slice(&u32::try_from(path.len()).unwrap().to_le_bytes());
        payload.extend_from_slice(path);
        payload.extend_from_slice(&u64::try_from(content.len()).unwrap().to_le_bytes());
        payload.extend_from_slice(content);
    }
    payload
}

fn payload_with_file(path: &[u8], content: &[u8]) -> Vec<u8> {
    payload_with_files(b"main.lsh", &[(path, content)])
}

#[test]
fn a_trailer_with_a_bad_version_is_damaged() {
    let mut bytes = appended();
    let version_at = bytes.len() - TRAILER_LEN + MAGIC.len();
    bytes[version_at..version_at + 4].copy_from_slice(&(VERSION + 1).to_le_bytes());
    assert_eq!(read(&bytes), Err(Damaged));
}

#[test]
fn a_trailer_with_a_bad_length_is_damaged() {
    let mut bytes = appended();
    let length_at = bytes.len() - TRAILER_LEN + MAGIC.len() + 4;
    let too_long = u64::try_from(bytes.len()).unwrap() + 1;
    bytes[length_at..length_at + 8].copy_from_slice(&too_long.to_le_bytes());
    assert_eq!(read(&bytes), Err(Damaged));
    bytes[length_at..length_at + 8].copy_from_slice(&0_u64.to_le_bytes());
    assert_eq!(read(&bytes), Err(Damaged));
}

#[test]
fn a_changed_payload_byte_is_damaged() {
    let mut bytes = appended();
    let payload_at = bytes.len() - TRAILER_LEN - 1;
    bytes[payload_at] ^= 1;
    assert_eq!(read(&bytes), Err(Damaged));
}

#[test]
fn a_trailer_with_a_bad_checksum_is_damaged() {
    let mut bytes = appended();
    let digest_at = bytes.len() - TRAILER_LEN + MAGIC.len() + 4 + 8;
    bytes[digest_at] ^= 1;
    assert_eq!(read(&bytes), Err(Damaged));
}

#[test]
fn a_trailer_with_reserved_bytes_is_damaged() {
    let mut bytes = appended();
    let reserved_at = bytes.len() - 4;
    bytes[reserved_at] = 1;
    assert_eq!(read(&bytes), Err(Damaged));
    assert_eq!(base(&bytes), bytes.as_slice());
}

#[test]
fn a_payload_with_trailing_bytes_is_damaged() {
    let mut payload = encode(&sample());
    payload.push(0);
    assert_eq!(read(&with_trailer(&payload)), Err(Damaged));
}

#[test]
fn a_payload_with_an_unsafe_path_is_damaged() {
    let payload = payload_with_file(b"/abs.lsh", b"");
    assert_eq!(read(&with_trailer(&payload)), Err(Damaged));
}

#[test]
fn a_payload_out_of_path_order_is_damaged() {
    let payload = payload_with_files(b"a.lsh", &[(b"b.lsh", b"b"), (b"a.lsh", b"a")]);
    assert_eq!(read(&with_trailer(&payload)), Err(Damaged));
}

#[test]
fn a_payload_with_duplicate_paths_is_damaged() {
    let payload = payload_with_files(b"main.lsh", &[(b"main.lsh", b"a"), (b"main.lsh", b"b")]);
    assert_eq!(read(&with_trailer(&payload)), Err(Damaged));
}

#[test]
fn a_payload_with_a_missing_entry_is_damaged() {
    let payload = payload_with_file(b"other.lsh", b"");
    assert_eq!(read(&with_trailer(&payload)), Err(Damaged));
}

#[test]
fn a_payload_with_a_non_utf8_path_is_damaged() {
    let payload = payload_with_file(&[0xFF, 0xFE], b"");
    assert_eq!(read(&with_trailer(&payload)), Err(Damaged));
}

#[test]
fn a_truncated_payload_with_a_valid_checksum_is_damaged() {
    let payload = 1_u32.to_le_bytes();
    assert_eq!(read(&with_trailer(&payload)), Err(Damaged));
}

#[test]
fn a_payload_with_a_truncated_path_is_damaged() {
    let mut payload = 1_u32.to_le_bytes().to_vec();
    payload.extend_from_slice(&8_u32.to_le_bytes());
    payload.extend_from_slice(b"main.lsh");
    payload.extend_from_slice(&8_u32.to_le_bytes());
    payload.extend_from_slice(b"ab");
    assert_eq!(read(&with_trailer(&payload)), Err(Damaged));
}

#[test]
fn a_payload_with_a_truncated_content_is_damaged() {
    let mut payload = payload_with_file(b"main.lsh", b"");
    let length_at = payload.len() - 8;
    payload[length_at..].copy_from_slice(&8_u64.to_le_bytes());
    payload.extend_from_slice(b"abc");
    assert_eq!(read(&with_trailer(&payload)), Err(Damaged));
}

#[test]
fn a_bad_payload_under_a_valid_trailer_is_stripped_by_base() {
    let bytes = with_trailer(&1_u32.to_le_bytes());
    assert_eq!(read(&bytes), Err(Damaged));
    assert_eq!(base(&bytes), PLAIN);
    assert_eq!(append(&bytes, &sample()), append(PLAIN, &sample()));
}

#[test]
fn errors_have_messages() {
    let cases = [
        (InvalidBundle::EmptyPath, "a bundle path is empty"),
        (
            InvalidBundle::AbsolutePath,
            "a bundle path is absolute or has a drive prefix",
        ),
        (InvalidBundle::ParentPath, "a bundle path has a `..` part"),
        (
            InvalidBundle::BackslashPath,
            "a bundle path contains a backslash",
        ),
        (
            InvalidBundle::NonCanonicalPath,
            "a bundle path has an empty or `.` part",
        ),
        (InvalidBundle::NulPath, "a bundle path contains a null byte"),
        (
            InvalidBundle::DuplicatePath,
            "two bundle files have the same path",
        ),
        (
            InvalidBundle::MissingEntry,
            "the entry path is not one of the bundle files",
        ),
        (
            InvalidBundle::TooLarge,
            "the bundle is too large for its format",
        ),
    ];
    for (reason, message) in cases {
        assert_eq!(reason.to_string(), message);
    }
    assert_eq!(Damaged.to_string(), "the bundle is damaged");
}
