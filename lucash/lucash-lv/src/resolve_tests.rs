use std::{fs, path::Path};

use crate::{
    lockfile::Lockfile,
    resolve::Resolver,
    settings::{Mode, Settings},
    test_mirror::Mirror,
    tree_tests::write_files,
};

pub const RETRY: &str = "github.com/acme/retry";

pub struct World {
    pub mirror: Mirror,
    pub cache: tempfile::TempDir,
    pub project: tempfile::TempDir,
}

impl World {
    pub fn new() -> Self {
        let mirror = Mirror::new();
        mirror.publish(RETRY, "v1.0.0", &[("mod.lsh", "one\n")]);
        mirror.publish(RETRY, "v1.2.0", &[("mod.lsh", "two\n")]);
        mirror.publish(RETRY, "v2.0.0", &[("mod.lsh", "major\n")]);
        Self {
            mirror,
            cache: tempfile::tempdir().unwrap(),
            project: tempfile::tempdir().unwrap(),
        }
    }

    pub fn settings(&self, mode: Mode) -> Settings {
        Settings {
            cache: self.cache.path().to_path_buf(),
            mode,
            git_mirror: Some(self.mirror.base()),
            bin: None,
            proxy: None,
            private: Vec::new(),
            sumdb: None,
            sumdb_key: String::from(crate::head::SUM_KEY),
        }
    }

    pub fn module(
        &self,
        mode: Mode,
        lock: Option<&Path>,
        specifier: &str,
    ) -> Result<String, String> {
        let settings = self.settings(mode);
        let path = Resolver {
            settings: &settings,
            lock,
        }
        .module(specifier)?;
        fs::read_to_string(path).map_err(|error| error.to_string())
    }

    pub fn locked(&self) -> Lockfile {
        Lockfile::load(self.project.path()).unwrap()
    }

    pub fn empty_cache(&self) {
        fs::remove_dir_all(self.cache.path()).unwrap();
    }
}

#[test]
fn without_a_lockfile_the_first_import_fetches_the_highest_matching_tag() {
    let world = World::new();

    assert_eq!(
        world.module(Mode::Online, None, "gh:acme/retry@^1"),
        Ok(String::from("two\n"))
    );
}

#[test]
fn without_a_lockfile_a_cached_match_needs_no_network() {
    let world = World::new();
    world
        .module(Mode::Online, None, "gh:acme/retry@^1")
        .unwrap();
    world
        .mirror
        .publish(RETRY, "v1.3.0", &[("mod.lsh", "three\n")]);
    fs::remove_dir_all(world.mirror.repository(RETRY)).unwrap();

    assert_eq!(
        world.module(Mode::Online, None, "gh:acme/retry@^1"),
        Ok(String::from("two\n"))
    );
}

#[test]
fn with_a_lockfile_a_new_specifier_gets_the_newest_tag_and_a_lock_entry() {
    let world = World::new();
    let lock = Some(world.project.path());
    world
        .module(Mode::Online, None, "gh:acme/retry@^1")
        .unwrap();
    world
        .mirror
        .publish(RETRY, "v1.3.0", &[("mod.lsh", "three\n")]);

    assert_eq!(
        world.module(Mode::Online, lock, "gh:acme/retry@^1"),
        Ok(String::from("three\n"))
    );
    let lockfile = world.locked();
    let entry = lockfile.get("gh:acme/retry@^1").unwrap();
    assert_eq!(entry.version.to_string(), "1.3.0");
    assert_eq!(entry.tag, "v1.3.0");
}

#[test]
fn a_locked_version_stays_when_a_newer_tag_comes() {
    let world = World::new();
    let lock = Some(world.project.path());
    world
        .module(Mode::Online, lock, "gh:acme/retry@^1")
        .unwrap();
    world
        .mirror
        .publish(RETRY, "v1.3.0", &[("mod.lsh", "three\n")]);

    assert_eq!(
        world.module(Mode::Online, lock, "gh:acme/retry@^1"),
        Ok(String::from("two\n"))
    );
}

#[test]
fn a_locked_version_that_the_cache_lost_comes_again_from_its_tag() {
    let world = World::new();
    let lock = Some(world.project.path());
    world
        .module(Mode::Online, lock, "gh:acme/retry@^1")
        .unwrap();
    world.empty_cache();

    assert_eq!(
        world.module(Mode::Online, lock, "gh:acme/retry@^1"),
        Ok(String::from("two\n"))
    );
}

#[test]
fn a_moved_tag_with_other_content_stops_the_import() {
    let world = World::new();
    let lock = Some(world.project.path());
    world
        .module(Mode::Online, lock, "gh:acme/retry@^1")
        .unwrap();
    let old = world.locked().get("gh:acme/retry@^1").unwrap().hash.clone();
    world.empty_cache();
    world
        .mirror
        .publish(RETRY, "v1.2.0", &[("mod.lsh", "changed\n")]);

    let error = world
        .module(Mode::Online, lock, "gh:acme/retry@^1")
        .unwrap_err();

    assert!(
        error.starts_with("tag v1.2.0 of github.com/acme/retry has hash sha256:"),
        "{error}"
    );
    assert!(
        error.ends_with(&format!(", but lucash.lock has {old}")),
        "{error}"
    );
}

#[test]
fn offline_a_package_that_is_not_in_the_cache_is_an_error() {
    let world = World::new();
    let lock = Some(world.project.path());
    let offline =
        "the package is not in the cache, and lucash is offline; run `lv sync` while online";

    assert_eq!(
        world.module(Mode::Offline, None, "gh:acme/retry@^1"),
        Err(String::from(offline))
    );
    world
        .module(Mode::Online, lock, "gh:acme/retry@^1")
        .unwrap();
    world.empty_cache();
    assert_eq!(
        world.module(Mode::Offline, lock, "gh:acme/retry@^1"),
        Err(String::from(offline))
    );
}

#[test]
fn offline_a_cached_match_is_found_and_locked() {
    let world = World::new();
    let lock = Some(world.project.path());
    world
        .module(Mode::Online, None, "gh:acme/retry@^1")
        .unwrap();

    assert_eq!(
        world.module(Mode::Offline, lock, "gh:acme/retry@^1"),
        Ok(String::from("two\n"))
    );
    assert!(world.locked().get("gh:acme/retry@^1").is_some());
}

#[test]
fn read_only_finds_a_cached_match_and_writes_nothing() {
    let world = World::new();
    let lock = Some(world.project.path());
    let missing = "the package is not in the cache; run `lv sync`";

    assert_eq!(
        world.module(Mode::ReadOnly, lock, "gh:acme/retry@^1"),
        Err(String::from(missing))
    );
    world
        .module(Mode::Online, None, "gh:acme/retry@^1")
        .unwrap();
    assert_eq!(
        world.module(Mode::ReadOnly, lock, "gh:acme/retry@^1"),
        Ok(String::from("two\n"))
    );
    assert!(!world.project.path().join("lucash.lock").exists());
}

#[test]
fn a_vendored_copy_of_a_locked_version_comes_first() {
    let world = World::new();
    let lock = Some(world.project.path());
    world
        .module(Mode::Online, lock, "gh:acme/retry@^1")
        .unwrap();
    write_files(
        world.project.path(),
        &[(
            "lucash_modules/github.com/acme/retry@1.2.0/mod.lsh",
            "vendored\n",
        )],
    );

    assert_eq!(
        world.module(Mode::Online, lock, "gh:acme/retry@^1"),
        Ok(String::from("vendored\n"))
    );
}

#[test]
fn no_matching_tag_is_an_error() {
    let world = World::new();

    assert_eq!(
        world.module(Mode::Online, None, "gh:acme/retry@^7"),
        Err(String::from("no tag of github.com/acme/retry matches ^7"))
    );
}
