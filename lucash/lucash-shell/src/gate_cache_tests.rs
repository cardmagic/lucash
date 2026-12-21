use std::{
    fs,
    path::{Path, PathBuf},
};

use lsc::{Diagnostic, Level, Mode, Script};

use crate::gate_cache::{GateCache, checked};

const MAIN: &str = "# typed: strict\nimport { check } from \"./hosts.lsh\"\ncheck web1\n";

struct Project {
    directory: tempfile::TempDir,
    cache: GateCache,
    checks: usize,
}

impl Project {
    fn new() -> Self {
        let directory = tempfile::tempdir().unwrap();
        fs::write(directory.path().join("hosts.lsh"), "# typed: strict\n").unwrap();
        let cache = GateCache::in_folder(&directory.path().join("cache"));
        Self {
            directory,
            cache,
            checks: 0,
        }
    }

    fn path(&self, name: &str) -> PathBuf {
        self.directory.path().join(name)
    }

    fn run(&mut self, source: &str, level: Level) -> Vec<Diagnostic> {
        self.run_with(source, level, Vec::new)
    }

    fn run_with(
        &mut self,
        source: &str,
        level: Level,
        errors: fn() -> Vec<Diagnostic>,
    ) -> Vec<Diagnostic> {
        let path = self.path("main.lsh");
        let checks = &mut self.checks;
        let mut check = |_script: &Script<'_>| {
            *checks += 1;
            errors()
        };
        checked(&script(&path, source), level, Some(&self.cache), &mut check)
    }
}

fn script<'script>(path: &'script Path, source: &'script str) -> Script<'script> {
    Script {
        name: "main.lsh",
        path,
        source,
        floor: Level::Off,
        packages: Mode::ReadOnly,
    }
}

fn type_error() -> Vec<Diagnostic> {
    vec![Diagnostic::in_file("main.lsh", String::from("bad"))]
}

#[test]
fn a_second_run_of_the_same_files_does_not_check_them_again() {
    let mut project = Project::new();

    project.run(MAIN, Level::Strict);
    project.run(MAIN, Level::Strict);

    assert_eq!(project.checks, 1);
}

#[test]
fn a_change_to_the_file_checks_it_again() {
    let mut project = Project::new();

    project.run(MAIN, Level::Strict);
    project.run(&format!("{MAIN}check web2\n"), Level::Strict);

    assert_eq!(project.checks, 2);
}

#[test]
fn a_change_to_an_imported_module_checks_the_file_again() {
    let mut project = Project::new();

    project.run(MAIN, Level::Strict);
    fs::write(project.path("hosts.lsh"), "# typed: strong\n").unwrap();
    project.run(MAIN, Level::Strict);
    project.run(MAIN, Level::Strict);

    assert_eq!(project.checks, 2);
}

#[test]
fn a_new_declaration_file_of_a_module_checks_the_file_again() {
    let mut project = Project::new();

    project.run(MAIN, Level::Strict);
    fs::write(project.path("hosts.d.lsh"), "export const port: number\n").unwrap();
    project.run(MAIN, Level::Strict);

    assert_eq!(project.checks, 2);
}

#[test]
fn another_level_checks_the_file_again() {
    let mut project = Project::new();

    project.run(MAIN, Level::Strict);
    project.run(MAIN, Level::Strong);

    assert_eq!(project.checks, 2);
}

#[test]
fn a_check_with_errors_is_not_kept() {
    let mut project = Project::new();

    let first = project.run_with(MAIN, Level::Strict, type_error);
    let second = project.run_with(MAIN, Level::Strict, type_error);

    assert_eq!((first.len(), second.len(), project.checks), (1, 1, 2));
}

#[test]
fn without_a_cache_each_run_checks_the_file() {
    let directory = tempfile::tempdir().unwrap();
    let path = directory.path().join("main.lsh");
    let mut checks = 0;
    let mut check = |_script: &Script<'_>| {
        checks += 1;
        Vec::new()
    };

    checked(&script(&path, MAIN), Level::Strict, None, &mut check);
    checked(&script(&path, MAIN), Level::Strict, None, &mut check);

    assert_eq!(checks, 2);
}

#[test]
fn a_cache_folder_that_cannot_be_written_checks_each_run() {
    let mut project = Project::new();
    fs::write(project.path("cache"), "a file, not a folder").unwrap();

    project.run(MAIN, Level::Strict);
    project.run(MAIN, Level::Strict);

    assert_eq!(project.checks, 2);
}

const WASM_MANIFEST: &str = "[package]\nmain = 'mod.wasm'\n[extension]\nabi = 'lucash-v1'\nbackend = 'wasm'\npermissions = {}\n";

fn vendored_wasm(folder: &Path) -> PathBuf {
    use lucash_lv::{
        lockfile::Lockfile, resolve::vendor_folder, resolved::Resolved, specifier::Specifier,
        tree::hash, version::Version,
    };
    let specifier = Specifier::parse("gh:acme/gate-wasm@^1").unwrap();
    let version = Version::parse("1.0.0").unwrap();
    let package = vendor_folder(folder, &specifier, version);
    fs::create_dir_all(&package).unwrap();
    fs::write(folder.join("lucash.toml"), "").unwrap();
    fs::write(package.join("lucash.toml"), WASM_MANIFEST).unwrap();
    fs::write(
        package.join("mod.d.lsh"),
        "export function add(a: number, b: number): number\n",
    )
    .unwrap();
    fs::write(
        package.join("mod.wasm"),
        [
            0, 97, 115, 109, 1, 0, 0, 0, 1, 7, 1, 96, 2, 126, 126, 1, 126, 3, 2, 1, 0, 7, 7, 1, 3,
            97, 100, 100, 0, 0, 10, 9, 1, 7, 0, 32, 0, 32, 1, 124, 11,
        ],
    )
    .unwrap();
    let mut lock = Lockfile::load(folder).unwrap();
    lock.insert(
        specifier.package(),
        Resolved {
            version,
            tag: "v1.0.0".to_owned(),
            commit: "0".repeat(40),
            hash: hash(&package).unwrap(),
            extension: true,
        },
    );
    lock.save().unwrap();

    package
}

#[test]
fn a_changed_wasm_extension_manifest_invalidates_a_passed_gate() {
    let project = Project::new();
    let package = vendored_wasm(project.directory.path());
    let path = project.path("main.lsh");
    let main = script(
        &path,
        "# typed: strict\nimport { add } from \"gh:acme/gate-wasm@^1\"\nadd 1 2\n",
    );
    let mut checks = 0;
    let mut check = |script: &Script<'_>| {
        checks += 1;
        lsc::check_script(script)
    };
    assert_eq!(
        checked(&main, Level::Strict, Some(&project.cache), &mut check),
        Vec::<Diagnostic>::new()
    );
    assert_eq!(
        checked(&main, Level::Strict, Some(&project.cache), &mut check),
        Vec::<Diagnostic>::new()
    );
    fs::write(
        package.join("lucash.toml"),
        WASM_MANIFEST.replace("lucash-v1", "lucash-v2"),
    )
    .unwrap();
    let invalid = checked(&main, Level::Strict, Some(&project.cache), &mut check);
    assert!(
        invalid
            .iter()
            .any(|diagnostic| diagnostic.to_string().contains("extension requires abi"))
    );
    assert_eq!(checks, 2);
}
