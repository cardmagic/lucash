use std::path::{Path, PathBuf};

use crate::file_operations::{
    Removal, Temporary, make_folder, make_folder_and_parents, make_temporary, remove,
    remove_folder, touch,
};

struct Scratch(PathBuf);

impl Scratch {
    fn new(name: &str) -> Self {
        let token = lucash_lv::temporary::random_token();
        let path = lucash_lv::temporary::folder().join(format!("lucash-files-{name}-{token}"));
        std::fs::create_dir_all(&path).unwrap();
        Self(path)
    }

    fn path(&self, name: &str) -> PathBuf {
        self.0.join(name)
    }
}

impl Drop for Scratch {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

const FORCE: Removal = Removal {
    force: true,
    recursive: false,
};
const RECURSIVE: Removal = Removal {
    force: false,
    recursive: true,
};
const PLAIN: Removal = Removal {
    force: false,
    recursive: false,
};

#[test]
fn make_folder_makes_one_folder() {
    let scratch = Scratch::new("make");

    make_folder(&scratch.path("one")).unwrap();

    assert!(scratch.path("one").is_dir());
}

#[test]
fn make_folder_with_parents_makes_each_folder_and_accepts_one_that_exists() {
    let scratch = Scratch::new("parents");

    make_folder_and_parents(&scratch.path("a/b/c")).unwrap();
    make_folder_and_parents(&scratch.path("a/b/c")).unwrap();

    assert!(scratch.path("a/b/c").is_dir());
}

#[test]
fn make_folder_without_parents_reports_a_missing_parent_and_a_folder_that_exists() {
    let scratch = Scratch::new("errors");
    make_folder(&scratch.path("there")).unwrap();

    assert!(make_folder(&scratch.path("missing/child")).is_err());
    assert!(make_folder(&scratch.path("there")).is_err());
}

#[test]
fn remove_removes_a_file() {
    let scratch = Scratch::new("file");
    std::fs::write(scratch.path("f"), "x").unwrap();

    remove(&scratch.path("f"), PLAIN).unwrap();

    assert!(!scratch.path("f").exists());
}

#[test]
fn remove_needs_recursive_for_a_folder() {
    let scratch = Scratch::new("folder");
    make_folder_and_parents(&scratch.path("d/e")).unwrap();
    std::fs::write(scratch.path("d/e/f"), "x").unwrap();

    let refused = remove(&scratch.path("d"), PLAIN);
    remove(&scratch.path("d"), RECURSIVE).unwrap();

    assert_eq!(refused.unwrap_err(), "is a folder");
    assert!(!scratch.path("d").exists());
}

#[test]
fn remove_reports_a_missing_file_unless_forced() {
    let scratch = Scratch::new("missing");

    assert!(remove(&scratch.path("gone"), PLAIN).is_err());
    assert!(remove(&scratch.path("gone"), FORCE).is_ok());
}

#[test]
fn remove_folder_removes_only_an_empty_folder() {
    let scratch = Scratch::new("rmdir");
    make_folder(&scratch.path("empty")).unwrap();
    make_folder(&scratch.path("full")).unwrap();
    std::fs::write(scratch.path("full/f"), "x").unwrap();

    remove_folder(&scratch.path("empty")).unwrap();

    assert!(!scratch.path("empty").exists());
    assert!(remove_folder(&scratch.path("full")).is_err());
}

#[test]
fn touch_makes_an_empty_file_and_keeps_the_text_of_a_file_that_exists() {
    let scratch = Scratch::new("touch");
    std::fs::write(scratch.path("kept"), "text").unwrap();

    touch(&scratch.path("new")).unwrap();
    touch(&scratch.path("kept")).unwrap();

    assert_eq!(std::fs::read_to_string(scratch.path("new")).unwrap(), "");
    assert_eq!(
        std::fs::read_to_string(scratch.path("kept")).unwrap(),
        "text"
    );
}

#[test]
fn touch_sets_the_time_of_a_file_that_exists_to_now() {
    let scratch = Scratch::new("touch-time");
    let path = scratch.path("old");
    let old = std::time::SystemTime::UNIX_EPOCH + std::time::Duration::from_secs(1_000_000);
    let file = std::fs::File::create(&path).unwrap();
    file.set_modified(old).unwrap();
    drop(file);

    touch(&path).unwrap();

    let modified = std::fs::metadata(&path).unwrap().modified().unwrap();
    assert!(
        modified > old + std::time::Duration::from_hours(24),
        "{modified:?}"
    );
}

#[test]
fn make_temporary_replaces_the_last_xs_and_makes_a_file_or_a_folder() {
    let scratch = Scratch::new("mktemp");
    let template = scratch.path("run.XXXXXX");

    let file = make_temporary(&template, Temporary::File).unwrap();
    let folder = make_temporary(&template, Temporary::Folder).unwrap();

    assert!(file.is_file());
    assert!(folder.is_dir());
    assert_ne!(file, folder);
    let name = file.file_name().unwrap().to_string_lossy().into_owned();
    assert!(name.starts_with("run.") && name.len() == 10, "{name}");
    assert!(!name.ends_with("XXXXXX"), "{name}");
}

#[test]
fn make_temporary_needs_three_xs_at_the_end() {
    let scratch = Scratch::new("template");

    let error = make_temporary(&scratch.path("run.XX"), Temporary::File).unwrap_err();

    assert_eq!(
        error,
        "the template needs at least 3 X characters at its end"
    );
    assert!(!Path::new(&scratch.path("run.XX")).exists());
}
