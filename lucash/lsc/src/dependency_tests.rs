use std::{fs, path::PathBuf};

use crate::{Level, Mode, Script, dependencies};

/// Writes the script into the folder, so that its real path exists, as
/// it does for the gate, and returns its dependencies.
fn dependencies_of(directory: &std::path::Path, source: &str) -> Vec<PathBuf> {
    let path = directory.join("main.lsh");
    fs::write(&path, source).unwrap();
    let script = Script {
        name: "main.lsh",
        path: &path,
        source,
        floor: Level::Off,
        packages: Mode::ReadOnly,
    };
    dependencies(&script)
}

#[test]
fn the_dependencies_are_each_imported_module_and_its_declaration_file() {
    let directory = tempfile::tempdir().unwrap();
    fs::write(directory.path().join("hosts.lsh"), "# typed: strict\n").unwrap();
    let real = fs::canonicalize(directory.path()).unwrap();
    let source =
        "import { check } from \"./hosts.lsh\"\nimport * as log from \"./log.lsh\"\ncheck web1\n";

    assert_eq!(
        dependencies_of(directory.path(), source),
        vec![
            real.join("./hosts.d.lsh"),
            real.join("./hosts.lsh"),
            real.join("./log.d.lsh"),
            real.join("./log.lsh"),
        ]
    );
}

#[test]
fn a_script_without_imports_has_no_dependencies() {
    let directory = tempfile::tempdir().unwrap();

    assert_eq!(
        dependencies_of(directory.path(), "echo web1\n"),
        Vec::<PathBuf>::new()
    );
}

#[test]
fn a_package_import_depends_on_the_lockfile_of_the_project() {
    let directory = tempfile::tempdir().unwrap();
    fs::write(directory.path().join("lucash.toml"), "").unwrap();
    let real = fs::canonicalize(directory.path()).unwrap();
    let source = "import { retry } from \"gh:acme/retry@^1\"\n";

    assert_eq!(
        dependencies_of(directory.path(), source),
        vec![real.join("lucash.lock")]
    );
}

#[test]
fn a_module_that_a_module_imports_is_a_dependency_once() {
    let directory = tempfile::tempdir().unwrap();
    fs::write(
        directory.path().join("lib.lsh"),
        "# typed: strict\nimport \"./state.lsh\"\n",
    )
    .unwrap();
    fs::write(
        directory.path().join("state.lsh"),
        "# typed: strict\nimport \"./lib.lsh\"\n",
    )
    .unwrap();
    let real = fs::canonicalize(directory.path()).unwrap();

    assert_eq!(
        dependencies_of(directory.path(), "import \"./lib.lsh\"\n"),
        vec![
            real.join("./lib.d.lsh"),
            real.join("./lib.lsh"),
            real.join("./state.d.lsh"),
            real.join("./state.lsh"),
        ]
    );
}
