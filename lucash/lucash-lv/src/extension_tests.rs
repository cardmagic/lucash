use std::fs;

use crate::{
    resolve_tests::{RETRY, World},
    settings::Mode,
    tree_tests::write_files,
};

pub const EXTENSION_MANIFEST: &str = "[package]\nmain = 'mod.wasm'\n[extension]\nabi = 'lucash-v1'\nbackend = 'wasm'\npermissions = {}\n";
pub const EXTENSION_SPEC: &str = "gh:acme/retry@^1";
pub const WASM_BYTES: &str = "\0asm\x01\0\0\0";
const DECLARATION: &str = "export function add(x: number): number\n";

pub fn extension_world() -> World {
    let world = World::new();
    world.mirror.publish(
        RETRY,
        "v1.5.0",
        &[
            ("lucash.toml", EXTENSION_MANIFEST),
            ("mod.wasm", WASM_BYTES),
            ("mod.d.lsh", DECLARATION),
        ],
    );
    world
}

pub fn extension_pair(world: &World) -> (std::path::PathBuf, std::path::PathBuf) {
    use crate::resolve::{ResolvedModule, Resolver};
    let settings = world.settings(Mode::Online);
    let resolver = Resolver {
        settings: &settings,
        lock: Some(world.project.path()),
    };
    let pair = match resolver.resolve_module(EXTENSION_SPEC).unwrap() {
        ResolvedModule::Wasm {
            module,
            declaration,
            ..
        } => Some((module, declaration)),
        ResolvedModule::Script(_) => None,
    };
    pair.unwrap()
}

#[test]
fn wasm_pair_is_resolved_and_locked_as_an_extension_without_shell_execution() {
    use crate::resolve::{ResolvedModule, Resolver};
    let world = extension_world();
    let (module, declaration) = extension_pair(&world);
    assert_eq!(module.file_name().unwrap(), "mod.wasm");
    assert_eq!(declaration.file_name().unwrap(), "mod.d.lsh");
    assert!(world.locked().packages().next().unwrap().1.extension);
    let settings = world.settings(Mode::Offline);
    let resolver = Resolver {
        settings: &settings,
        lock: Some(world.project.path()),
    };
    assert!(matches!(
        resolver.resolve_module(EXTENSION_SPEC).unwrap(),
        ResolvedModule::Wasm { .. }
    ));
    assert!(resolver.module(EXTENSION_SPEC).is_err());
    assert!(
        resolver
            .resolve_module("gh:acme/retry@^1/mod.wasm")
            .is_err()
    );
}

#[test]
fn tampering_with_either_extension_file_breaks_the_offline_lock() {
    use crate::resolve::Resolver;
    let world = extension_world();
    let (module, declaration) = extension_pair(&world);
    let settings = world.settings(Mode::Offline);
    let resolver = Resolver {
        settings: &settings,
        lock: Some(world.project.path()),
    };
    fs::write(&declaration, "tampered").unwrap();
    assert!(
        resolver
            .resolve_module(EXTENSION_SPEC)
            .unwrap_err()
            .contains("hash")
    );
    fs::write(&declaration, DECLARATION).unwrap();
    fs::write(&module, format!("{WASM_BYTES}tampered")).unwrap();
    assert!(
        resolver
            .resolve_module(EXTENSION_SPEC)
            .unwrap_err()
            .contains("hash")
    );
}

#[test]
fn editing_extension_manifest_cannot_downgrade_to_shell_in_cache_or_vendor() {
    use crate::resolve::Resolver;
    let world = extension_world();
    let (module, _) = extension_pair(&world);
    let settings = world.settings(Mode::Offline);
    let resolver = Resolver {
        settings: &settings,
        lock: Some(world.project.path()),
    };
    let folder = module.parent().unwrap();
    fs::write(folder.join("lucash.toml"), "[package]\nmain = 'mod.lsh'\n").unwrap();
    fs::write(folder.join("mod.lsh"), "echo downgrade\n").unwrap();
    assert!(resolver.resolve_module(EXTENSION_SPEC).is_err());
    write_files(
        world.project.path(),
        &[
            (
                "lucash_modules/github.com/acme/retry@1.5.0/lucash.toml",
                "[package]\nmain = 'mod.lsh'\n",
            ),
            (
                "lucash_modules/github.com/acme/retry@1.5.0/mod.lsh",
                "echo downgrade\n",
            ),
        ],
    );
    assert!(resolver.resolve_module(EXTENSION_SPEC).is_err());
}

#[test]
fn an_incomplete_wasm_pair_is_rejected() {
    use crate::resolve::Resolver;
    let world = World::new();
    world.mirror.publish(
        RETRY,
        "v1.5.0",
        &[
            ("lucash.toml", EXTENSION_MANIFEST),
            ("mod.wasm", WASM_BYTES),
        ],
    );
    let settings = world.settings(Mode::Online);
    let resolver = Resolver {
        settings: &settings,
        lock: None,
    };
    assert!(resolver.resolve_module(EXTENSION_SPEC).is_err());
}

#[test]
fn raw_wasm_modules_are_never_sourced_as_shell() {
    use crate::resolve::Resolver;
    let world = World::new();
    world.mirror.publish(
        RETRY,
        "v1.5.0",
        &[("mod.lsh", WASM_BYTES), ("raw.wasm", "\0asm")],
    );
    let settings = world.settings(Mode::Online);
    let resolver = Resolver {
        settings: &settings,
        lock: None,
    };
    assert!(resolver.resolve_module(EXTENSION_SPEC).is_err());
    assert!(
        resolver
            .resolve_module("gh:acme/retry@^1/raw.wasm")
            .is_err()
    );
}

#[cfg(unix)]
#[test]
fn an_extension_pair_cannot_be_a_symlink_or_exceed_the_declared_bounds() {
    use crate::resolve::Resolver;
    use std::os::unix::fs::symlink;
    let world = extension_world();
    let (module, declaration) = extension_pair(&world);
    let settings = world.settings(Mode::Offline);
    let resolver = Resolver {
        settings: &settings,
        lock: Some(world.project.path()),
    };
    fs::write(&module, vec![0; 1024 * 1024 + 1]).unwrap();
    assert!(
        resolver
            .resolve_module(EXTENSION_SPEC)
            .unwrap_err()
            .contains("at most")
    );
    fs::write(&module, WASM_BYTES).unwrap();
    let outside = world.project.path().join("outside.d.lsh");
    fs::write(&outside, DECLARATION).unwrap();
    fs::remove_file(&declaration).unwrap();
    symlink(&outside, &declaration).unwrap();
    assert!(
        resolver
            .resolve_module(EXTENSION_SPEC)
            .unwrap_err()
            .contains("regular")
    );
}

#[test]
fn an_extension_lock_kind_cannot_disagree_with_the_cache_index() {
    use crate::{lockfile::Lockfile, resolve::Resolver};
    let world = extension_world();
    extension_pair(&world);
    let settings = world.settings(Mode::Offline);
    let resolver = Resolver {
        settings: &settings,
        lock: Some(world.project.path()),
    };
    let mut lock = Lockfile::load(world.project.path()).unwrap();
    let mut altered = lock.get(EXTENSION_SPEC).unwrap().clone();
    altered.extension = false;
    lock.insert(EXTENSION_SPEC, altered);
    lock.save().unwrap();
    assert!(
        resolver
            .resolve_module(EXTENSION_SPEC)
            .unwrap_err()
            .contains("cache and lock")
    );
}
