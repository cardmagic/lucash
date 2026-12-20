use crate::bundle::{
    Bundle, File, InvalidBundle, MAGIC, TRAILER_LEN, VERSION, append, base, encode, read,
};
use crate::sha256::Sha256;

const PLAIN: &[u8] = b"lucash binary";

fn file(path: &str, content: &[u8]) -> File {
    File {
        path: path.to_owned(),
        content: content.to_vec(),
    }
}

fn sample() -> Bundle {
    Bundle::new(
        "main.lsh",
        vec![
            file(
                "lib/util.lsh",
                b"export function add(a, b) { return a + b }\n",
            ),
            file("main.lsh", b"import \"./lib/util.lsh\"\n"),
        ],
    )
    .unwrap()
}

fn appended() -> Vec<u8> {
    append(PLAIN, &sample())
}

#[test]
fn a_bundle_round_trips_through_append_and_read() {
    let bundle = sample();
    let bytes = append(PLAIN, &bundle);
    assert_eq!(read(&bytes).unwrap(), Some(bundle));
    assert_eq!(base(&bytes), PLAIN);
}

#[test]
fn bytes_without_a_trailer_have_no_bundle() {
    assert_eq!(read(PLAIN).unwrap(), None);
    assert_eq!(read(b"").unwrap(), None);
    assert_eq!(read(b"less than a trailer").unwrap(), None);
    assert_eq!(base(PLAIN), PLAIN);
}

#[test]
fn a_plain_binary_of_a_full_trailer_length_has_no_bundle() {
    let mut plain = vec![0_u8; TRAILER_LEN];
    plain[TRAILER_LEN - MAGIC.len()..].copy_from_slice(MAGIC);
    assert_eq!(read(&plain).unwrap(), None);
    assert_eq!(base(&plain), plain.as_slice());
}

#[test]
fn files_in_any_order_encode_to_the_same_bytes() {
    let first = Bundle::new(
        "main.lsh",
        vec![
            file("b.lsh", b"b"),
            file("main.lsh", b"m"),
            file("a.lsh", b"a"),
        ],
    )
    .unwrap();
    let second = Bundle::new(
        "main.lsh",
        vec![
            file("a.lsh", b"a"),
            file("main.lsh", b"m"),
            file("b.lsh", b"b"),
        ],
    )
    .unwrap();
    assert_eq!(first, second);
    assert_eq!(append(PLAIN, &first), append(PLAIN, &second));
    let paths: Vec<&str> = first
        .files()
        .iter()
        .map(|file| file.path.as_str())
        .collect();
    assert_eq!(paths, ["a.lsh", "b.lsh", "main.lsh"]);
}

#[test]
fn unsafe_paths_are_rejected() {
    let cases = [
        ("", InvalidBundle::EmptyPath),
        ("/abs.lsh", InvalidBundle::AbsolutePath),
        ("C:/abs.lsh", InvalidBundle::AbsolutePath),
        ("C:abs.lsh", InvalidBundle::AbsolutePath),
        ("a/../b.lsh", InvalidBundle::ParentPath),
        ("a\\b.lsh", InvalidBundle::BackslashPath),
        ("./a.lsh", InvalidBundle::NonCanonicalPath),
        (concat!("a/", "/b.lsh"), InvalidBundle::NonCanonicalPath),
        ("a/", InvalidBundle::NonCanonicalPath),
        ("a\0b.lsh", InvalidBundle::NulPath),
    ];
    for (path, reason) in cases {
        let bad_entry = Bundle::new(path, vec![file("main.lsh", b"")]);
        assert_eq!(bad_entry, Err(reason));
        let bad_file = Bundle::new("main.lsh", vec![file(path, b"")]);
        assert_eq!(bad_file, Err(reason));
    }
}

#[test]
fn the_first_bad_part_of_a_path_gives_the_reason() {
    let cases = [
        ("../a/", InvalidBundle::ParentPath),
        (concat!("a/", "/../b.lsh"), InvalidBundle::NonCanonicalPath),
        ("./../b.lsh", InvalidBundle::NonCanonicalPath),
    ];
    for (path, reason) in cases {
        let bundle = Bundle::new("main.lsh", vec![file("main.lsh", b""), file(path, b"")]);
        assert_eq!(bundle, Err(reason), "{path}");
    }
}

#[test]
fn duplicate_and_missing_paths_are_rejected() {
    let duplicated = Bundle::new(
        "main.lsh",
        vec![file("main.lsh", b"a"), file("main.lsh", b"b")],
    );
    assert_eq!(duplicated, Err(InvalidBundle::DuplicatePath));
    let missing = Bundle::new("main.lsh", vec![file("other.lsh", b"")]);
    assert_eq!(missing, Err(InvalidBundle::MissingEntry));
    let empty = Bundle::new("main.lsh", Vec::new());
    assert_eq!(empty, Err(InvalidBundle::MissingEntry));
}

#[test]
fn base_removes_an_existing_bundle_and_leaves_a_plain_binary_unchanged() {
    assert_eq!(base(PLAIN), PLAIN);
    let bundle = sample();
    let bytes = append(PLAIN, &bundle);
    assert_eq!(base(&bytes), PLAIN);
    assert_eq!(read(&bytes).unwrap(), Some(bundle));
    let mut damaged = bytes;
    let version_at = damaged.len() - TRAILER_LEN + MAGIC.len();
    damaged[version_at] = 2;
    assert_eq!(base(&damaged), damaged.as_slice());
}

#[test]
fn appending_to_a_bundled_binary_keeps_one_bundle() {
    let first = appended();
    let again = append(&first, &sample());
    assert_eq!(again, appended());
    assert_eq!(base(&again), PLAIN);
    assert_eq!(read(&again).unwrap(), Some(sample()));
}

#[test]
fn the_payload_follows_the_format() {
    let bundle = Bundle::new("main.lsh", vec![file("main.lsh", b"hi")]).unwrap();
    let bytes = append(PLAIN, &bundle);
    let payload = encode(&bundle);
    let payload_at = PLAIN.len();
    assert_eq!(payload.len(), 38);
    assert_eq!(&bytes[payload_at..payload_at + 4], &1_u32.to_le_bytes());
    assert_eq!(&bytes[payload_at + 4..payload_at + 8], &8_u32.to_le_bytes());
    assert_eq!(
        &bytes[payload_at + 8..payload_at + 16],
        b"main.lsh".as_slice()
    );
    assert_eq!(
        &bytes[payload_at + 16..payload_at + 20],
        &8_u32.to_le_bytes()
    );
    assert_eq!(
        &bytes[payload_at + 20..payload_at + 28],
        b"main.lsh".as_slice()
    );
    assert_eq!(
        &bytes[payload_at + 28..payload_at + 36],
        &2_u64.to_le_bytes()
    );
    assert_eq!(&bytes[payload_at + 36..payload_at + 38], b"hi".as_slice());
}

#[test]
fn the_trailer_follows_the_format() {
    let bundle = Bundle::new("main.lsh", vec![file("main.lsh", b"hi")]).unwrap();
    let bytes = append(PLAIN, &bundle);
    let payload = encode(&bundle);
    let trailer_at = PLAIN.len() + payload.len();
    assert_eq!(bytes.len(), trailer_at + TRAILER_LEN);
    assert_eq!(&bytes[trailer_at..trailer_at + 16], MAGIC.as_slice());
    assert_eq!(
        &bytes[trailer_at + 16..trailer_at + 20],
        &VERSION.to_le_bytes()
    );
    assert_eq!(
        &bytes[trailer_at + 20..trailer_at + 28],
        &38_u64.to_le_bytes()
    );
    let mut hasher = Sha256::new();
    hasher.update(&payload);
    let digest = hasher.finish();
    assert_eq!(&bytes[trailer_at + 28..trailer_at + 60], digest.as_slice());
    assert_eq!(&bytes[trailer_at + 60..trailer_at + 64], &[0, 0, 0, 0]);
}
