use std::{fs, path::Path};

use crate::std_library::{FILES, cached_folder, digest_of, module_name, names, text};

fn lucash_files(folder: &Path, prefix: &str, found: &mut Vec<String>) {
    for entry in fs::read_dir(folder).unwrap() {
        let path = entry.unwrap().path();
        let name = path.file_name().unwrap().to_string_lossy().into_owned();
        if path.is_dir() && name != "test" && name != "lucash_modules" {
            lucash_files(&path, &format!("{prefix}{name}/"), found);
        } else if path.extension().is_some_and(|extension| extension == "lsh") {
            found.push(format!("{prefix}{name}"));
        }
    }
}

#[test]
fn each_lucash_file_of_the_std_folder_is_in_the_binary_with_its_text() {
    let folder = Path::new(env!("CARGO_MANIFEST_DIR")).join("../std");
    let mut on_disk = Vec::new();
    lucash_files(&folder, "", &mut on_disk);
    on_disk.sort();
    let mut embedded: Vec<String> = FILES
        .iter()
        .map(|(path, _text)| (*path).to_owned())
        .collect();
    embedded.sort();

    assert_eq!(embedded, on_disk);
    for (path, text) in FILES {
        assert_eq!(fs::read_to_string(folder.join(path)).unwrap(), *text);
    }
}

#[test]
fn the_names_are_the_files_at_the_top_of_the_folder() {
    assert_eq!(names(), ["cli", "prof", "terms", "wasm"]);
    assert!(text("terms").is_some());
    assert!(text("cli").is_some());
    assert!(text("cli/help").is_some());
}

#[test]
fn a_name_has_lowercase_letters_digits_and_hyphens_and_names_a_module() {
    assert_eq!(module_name("std:cli"), Ok("cli"));
    assert_eq!(module_name("std:terms"), Ok("terms"));
    for specifier in [
        "std:nope",
        "std:CLI",
        "std:cli/help",
        "std:../cli",
        "std:",
        "std:-cli",
    ] {
        let name = specifier.strip_prefix("std:").unwrap();
        assert_eq!(
            module_name(specifier),
            Err(format!("lucash has no standard module named {name}"))
        );
    }
}

#[test]
fn the_digest_changes_when_a_text_changes() {
    let first = digest_of(&[("a.lsh", "echo one\n")]);
    let second = digest_of(&[("a.lsh", "echo two\n")]);
    let moved = digest_of(&[("b.lsh", "echo one\n")]);

    assert_ne!(first, second);
    assert_ne!(first, moved);
    assert_eq!(first, digest_of(&[("a.lsh", "echo one\n")]));
}

#[test]
fn the_cache_gets_the_files_once_and_keeps_them() {
    let root = tempfile::tempdir().unwrap();
    let files = [("a.lsh", "echo a\n"), ("a/part.lsh", "echo part\n")];

    let folder = cached_folder(root.path(), &files).unwrap();
    fs::write(folder.join("marker"), "kept").unwrap();
    let again = cached_folder(root.path(), &files).unwrap();

    assert_eq!(folder, again);
    assert_eq!(
        fs::read_to_string(folder.join("a/part.lsh")).unwrap(),
        "echo part\n"
    );
    assert_eq!(fs::read_to_string(folder.join("marker")).unwrap(), "kept");
    assert!(folder.ends_with(format!("std/sha256-{}", digest_of(&files))));
}

#[test]
#[expect(
    clippy::needless_collect,
    reason = "each writer must start before the first join, so that they run at the same time"
)]
fn two_writers_at_the_same_time_both_get_the_folder() {
    let root = tempfile::tempdir().unwrap();
    let files = [("a.lsh", "echo a\n")];
    let folders: Vec<_> = std::thread::scope(|scope| {
        let writers: Vec<_> = (0..8)
            .map(|_index| scope.spawn(|| cached_folder(root.path(), &files)))
            .collect();
        writers
            .into_iter()
            .map(|writer| writer.join().unwrap())
            .collect()
    });

    for folder in &folders {
        assert_eq!(folder, folders.first().unwrap());
    }
    assert_eq!(
        fs::read_to_string(folders[0].as_ref().unwrap().join("a.lsh")).unwrap(),
        "echo a\n"
    );
}
