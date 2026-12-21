use std::fs;

use crate::{
    extension_tests::{
        EXTENSION_MANIFEST, EXTENSION_SPEC, WASM_BYTES, extension_pair, extension_world,
    },
    settings::Mode,
    tree_tests::write_files,
};

#[test]
fn project_lock_and_sync_refuse_a_tampered_marked_binary() {
    use crate::project::Project;
    let world = extension_world();
    write_files(
        world.project.path(),
        &[(
            "lucash.toml",
            "[dependencies]\nretry = 'gh:acme/retry@^1'\n",
        )],
    );
    let (module, _) = extension_pair(&world);
    let project = Project::find(world.project.path(), world.settings(Mode::Offline)).unwrap();
    assert!(project.sync().is_ok());
    let original_lock = fs::read(world.project.path().join("lucash.lock")).unwrap();
    fs::write(module, format!("{WASM_BYTES}tampered")).unwrap();
    assert!(project.lock().unwrap_err().contains("hash"));
    assert!(project.sync().unwrap_err().contains("hash"));
    assert_eq!(
        fs::read(world.project.path().join("lucash.lock")).unwrap(),
        original_lock
    );
}

#[test]
fn project_lock_and_sync_refuse_manifest_downgrade_before_dependency_walk() {
    use crate::project::Project;
    let world = extension_world();
    write_files(
        world.project.path(),
        &[(
            "lucash.toml",
            "[dependencies]\nretry = 'gh:acme/retry@^1'\n",
        )],
    );
    let (module, _) = extension_pair(&world);
    let project = Project::find(world.project.path(), world.settings(Mode::Offline)).unwrap();
    let original_lock = fs::read(world.project.path().join("lucash.lock")).unwrap();
    fs::write(
        module.parent().unwrap().join("lucash.toml"),
        "[package]\nmain = 'mod.lsh'\n[dependencies]\nuntrusted = 'gh:acme/nonexistent@^1'\n",
    )
    .unwrap();
    assert!(
        project
            .lock()
            .unwrap_err()
            .contains("extension manifest disagrees")
    );
    assert!(
        project
            .sync()
            .unwrap_err()
            .contains("extension manifest disagrees")
    );
    assert_eq!(
        fs::read(world.project.path().join("lucash.lock")).unwrap(),
        original_lock
    );
}

#[test]
fn latest_and_cached_reject_manifest_dependency_tampering() {
    use crate::{resolve::Resolver, specifier::Specifier};
    let world = extension_world();
    let (module, _) = extension_pair(&world);
    let locked = world.locked();
    let pinned = locked.get(EXTENSION_SPEC).unwrap();
    let specifier = Specifier::parse(EXTENSION_SPEC).unwrap();
    let settings = world.settings(Mode::Offline);
    let resolver = Resolver {
        settings: &settings,
        lock: None,
    };
    fs::write(
        module.parent().unwrap().join("lucash.toml"),
        format!("{EXTENSION_MANIFEST}[dependencies]\nuntrusted = 'gh:acme/nonexistent@^1'\n"),
    )
    .unwrap();
    assert!(resolver.latest(&specifier).unwrap_err().contains("hash"));
    assert!(
        resolver
            .cached(&specifier, pinned)
            .unwrap_err()
            .contains("hash")
    );
}
