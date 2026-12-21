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

#[test]
fn unmarked_package_cannot_supply_an_extension_dependency_manifest() {
    use crate::project::Project;
    let world = crate::resolve_tests::World::new();
    let script = world
        .module(Mode::Online, Some(world.project.path()), EXTENSION_SPEC)
        .unwrap();
    assert_eq!(script, "two\n");
    write_files(
        world.project.path(),
        &[(
            "lucash.toml",
            "[dependencies]\nretry = 'gh:acme/retry@^1'\n",
        )],
    );
    let locked = world.locked();
    let resolved = locked.get(EXTENSION_SPEC).unwrap();
    let folder = crate::cache::Cache::new(world.cache.path()).package(&resolved.hash);
    fs::write(
        folder.join("lucash.toml"),
        format!("{EXTENSION_MANIFEST}[dependencies]\nuntrusted = 'gh:acme/nonexistent@^1'\n"),
    )
    .unwrap();
    let project = Project::find(world.project.path(), world.settings(Mode::Offline)).unwrap();
    let original = fs::read(world.project.path().join("lucash.lock")).unwrap();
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
        original,
        fs::read(world.project.path().join("lucash.lock")).unwrap()
    );
}

#[test]
fn extension_snapshot_retains_authenticated_bytes_after_path_replacement() {
    use crate::resolve::{ResolvedModule, Resolver};
    let world = extension_world();
    let settings = world.settings(Mode::Online);
    let resolver = Resolver {
        settings: &settings,
        lock: Some(world.project.path()),
    };
    let result = resolver.resolve_module(EXTENSION_SPEC).unwrap();
    let pair = match result {
        ResolvedModule::Wasm {
            module,
            declaration,
            manifest,
            module_bytes,
            declaration_bytes,
        } => Some((
            module,
            declaration,
            manifest,
            module_bytes,
            declaration_bytes,
        )),
        ResolvedModule::Script(_) => None,
    };
    let (module, declaration, manifest, module_bytes, declaration_bytes) = pair.unwrap();
    let expected_declaration = fs::read(&declaration).unwrap();
    fs::remove_file(&module).unwrap();
    fs::write(&module, "untrusted replacement").unwrap();
    fs::write(&declaration, "untrusted replacement").unwrap();
    fs::write(&manifest, "[package]\nmain = 'mod.lsh'\n").unwrap();
    assert_eq!(module_bytes, WASM_BYTES.as_bytes());
    assert_eq!(declaration_bytes, expected_declaration);
    assert!(resolver.resolve_module(EXTENSION_SPEC).is_err());
}

#[test]
fn ordinary_package_with_wasm_asset_and_large_manifest_stays_a_script() {
    use crate::resolve_tests::{RETRY, World};
    let world = World::new();
    let manifest = format!(
        "[package]\nmain = 'mod.lsh'\n#{}\n",
        "a".repeat(1024 * 1024)
    );
    world.mirror.publish(
        RETRY,
        "v1.5.0",
        &[
            ("lucash.toml", &manifest),
            ("mod.lsh", "ordinary\n"),
            ("mod.wasm", WASM_BYTES),
        ],
    );
    assert_eq!(
        world
            .module(Mode::Online, Some(world.project.path()), EXTENSION_SPEC)
            .unwrap(),
        "ordinary\n"
    );
    assert!(!world.locked().get(EXTENSION_SPEC).unwrap().extension);
}

#[test]
fn extension_intake_digest_matches_existing_tree_format() {
    let world = extension_world();
    let (module, _) = extension_pair(&world);
    let hash = crate::tree::hash(module.parent().unwrap()).unwrap();
    assert_eq!(world.locked().get(EXTENSION_SPEC).unwrap().hash, hash);
}

#[test]
fn replacement_with_same_length_and_modified_time_still_fails_locked_digest() {
    use crate::resolve::Resolver;
    use std::io::Write;
    let world = extension_world();
    let (module, _) = extension_pair(&world);
    let original = fs::metadata(&module).unwrap();
    let modified = original.modified().unwrap();
    fs::remove_file(&module).unwrap();
    let replacement = fs::File::create(&module).unwrap();
    (&replacement).write_all(b"\0asm\x02\0\0\0").unwrap();
    replacement
        .set_times(fs::FileTimes::new().set_modified(modified))
        .unwrap();
    drop(replacement);
    let metadata = fs::metadata(&module).unwrap();
    assert_eq!(metadata.len(), original.len());
    assert_eq!(metadata.modified().unwrap(), modified);

    let settings = world.settings(Mode::Offline);
    let resolver = Resolver {
        settings: &settings,
        lock: Some(world.project.path()),
    };
    assert!(
        resolver
            .resolve_module(EXTENSION_SPEC)
            .unwrap_err()
            .contains("hash")
    );
}
