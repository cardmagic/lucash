use crate::{
    cli::Dispatch, cli_tests::run, lockfile::Lockfile, manifest::Manifest, resolve::Resolver,
    resolve_tests::World, settings::Mode, specifier::Specifier, tree_tests::write_files,
    version::Range,
};

const TOOL: &str = "github.com/acme/tool";

/// Publishes 1.0.0 and 1.1.0 of acme/tool, then a 1.2.0 whose
/// `lucash.toml` retracts the ranges.
fn retracting(world: &World, retract: &str) {
    world
        .mirror
        .publish(TOOL, "v1.0.0", &[("mod.lsh", "one\n")]);
    world
        .mirror
        .publish(TOOL, "v1.1.0", &[("mod.lsh", "eleven\n")]);
    publish_with_retract(world, "v1.2.0", retract);
}

fn publish_with_retract(world: &World, tag: &str, retract: &str) {
    let manifest = format!("[package]\nretract = [{retract}]\n");
    world.mirror.publish(
        TOOL,
        tag,
        &[("mod.lsh", "retracting\n"), ("lucash.toml", &manifest)],
    );
}

/// Whether a resolution uses the lockfile of the project of the world.
#[derive(Clone, Copy)]
enum Lock {
    Project,
    Without,
}

fn version_of(world: &World, mode: Mode, lock: Lock, text: &str) -> Result<String, String> {
    let settings = world.settings(mode);
    let lock = match lock {
        Lock::Project => Some(world.project.path()),
        Lock::Without => None,
    };
    Resolver {
        settings: &settings,
        lock,
    }
    .package(&Specifier::parse(text)?)
    .map(|package| package.resolved.version.to_string())
}

#[test]
fn the_manifest_gives_the_retracted_ranges() {
    let folder = tempfile::tempdir().unwrap();
    write_files(
        folder.path(),
        &[(
            "lucash.toml",
            "[package]\nretract = [\"1.4.0\", \"~1.5\"]\n",
        )],
    );

    let manifest = Manifest::read(folder.path()).unwrap();

    assert_eq!(
        manifest.retract,
        [
            Range::parse("1.4.0").unwrap(),
            Range::parse("~1.5").unwrap()
        ]
    );
}

#[test]
fn a_retract_entry_that_is_not_a_range_is_an_error() {
    let folder = tempfile::tempdir().unwrap();
    let path = folder.path().join("lucash.toml");
    write_files(
        folder.path(),
        &[("lucash.toml", "[package]\nretract = [\"soon\"]\n")],
    );

    assert_eq!(
        Manifest::read(folder.path()),
        Err(format!(
            "{}: `retract` in [package] must be a list of version ranges",
            path.display()
        ))
    );
}

#[test]
fn a_range_skips_a_version_that_its_newest_version_retracts() {
    let world = World::new();
    retracting(&world, "\"1.1.0\", \"1.2.0\"");

    assert_eq!(
        version_of(&world, Mode::Online, Lock::Without, "gh:acme/tool@^1"),
        Ok(String::from("1.0.0"))
    );
}

#[test]
fn a_retract_entry_can_be_a_range() {
    let world = World::new();
    retracting(&world, "\">=1.0.1\"");

    assert_eq!(
        version_of(&world, Mode::Online, Lock::Without, "gh:acme/tool@^1"),
        Ok(String::from("1.0.0"))
    );
}

#[test]
fn a_version_can_retract_itself() {
    let world = World::new();
    retracting(&world, "\"1.2.0\"");

    assert_eq!(
        version_of(&world, Mode::Online, Lock::Without, "gh:acme/tool@^1"),
        Ok(String::from("1.1.0"))
    );
}

#[test]
fn a_range_with_only_retracted_versions_is_an_error() {
    let world = World::new();
    retracting(&world, "\"1\"");

    assert_eq!(
        version_of(&world, Mode::Online, Lock::Without, "gh:acme/tool@^1"),
        Err(String::from(
            "each version of github.com/acme/tool that matches ^1 is retracted"
        ))
    );
}

#[test]
fn a_retraction_in_a_version_outside_the_range_does_not_count() {
    let world = World::new();
    retracting(&world, "");
    publish_with_retract(&world, "v2.0.0", "\"1.2.0\"");

    assert_eq!(
        version_of(&world, Mode::Online, Lock::Without, "gh:acme/tool@^1"),
        Ok(String::from("1.2.0"))
    );
}

#[test]
fn a_locked_version_stays_after_a_retraction() {
    let world = World::new();
    world
        .mirror
        .publish(TOOL, "v1.1.0", &[("mod.lsh", "eleven\n")]);
    version_of(&world, Mode::Online, Lock::Project, "gh:acme/tool@^1").unwrap();
    publish_with_retract(&world, "v1.2.0", "\"1.1.0\", \"1.2.0\"");

    assert_eq!(
        version_of(&world, Mode::Online, Lock::Project, "gh:acme/tool@^1"),
        Ok(String::from("1.1.0"))
    );
    let locked = Lockfile::load(world.project.path()).unwrap();
    assert_eq!(
        locked
            .get("gh:acme/tool@^1")
            .map(|resolved| resolved.tag.as_str()),
        Some("v1.1.0")
    );
}

#[test]
fn without_the_network_the_newest_matching_cached_version_gives_the_retractions() {
    let world = World::new();
    world
        .mirror
        .publish(TOOL, "v1.0.0", &[("mod.lsh", "one\n")]);
    world
        .mirror
        .publish(TOOL, "v1.1.0", &[("mod.lsh", "eleven\n")]);
    for range in ["=1.0.0", "=1.1.0"] {
        version_of(
            &world,
            Mode::Online,
            Lock::Without,
            &format!("gh:acme/tool@{range}"),
        )
        .unwrap();
    }
    publish_with_retract(&world, "v1.2.0", "\"1.1.0\", \"1.2.0\"");
    let self_retracted = version_of(&world, Mode::Online, Lock::Without, "gh:acme/tool@=1.2.0");

    assert!(self_retracted.is_err());
    assert_eq!(
        version_of(&world, Mode::Offline, Lock::Without, "gh:acme/tool@^1"),
        Ok(String::from("1.0.0"))
    );
}

#[test]
fn lv_lock_and_lv_sync_warn_about_a_locked_version_that_is_retracted() {
    let world = World::new();
    world
        .mirror
        .publish(TOOL, "v1.1.0", &[("mod.lsh", "eleven\n")]);
    write_files(
        world.project.path(),
        &[(
            "lucash.toml",
            "[dependencies]\ntool = \"gh:acme/tool@^1\"\n",
        )],
    );
    run(&world, &["lv", "lock"]);
    publish_with_retract(&world, "v1.2.0", "\"1.1.0\", \"1.2.0\"");
    let warning = "lv: warning: gh:acme/tool@^1 locks 1.1.0, and its author retracted it; \
                   to take another version, run lv remove and lv add\n";

    for command in ["lock", "sync"] {
        let result = run(&world, &["lv", command]);

        assert_eq!(result.dispatch, Dispatch::Exit(0), "{command}");
        assert_eq!(result.errors, warning, "{command}");
    }
}
