use std::{fs, path::Path};

use crate::{Level, Script, check_script};

const IMPORT: &str = "import { greet } from \"./lib.lsh\"\ngreet world\n";

fn messages_in(directory: &Path, source: &str) -> Vec<String> {
    let path = directory.join("main.lsh");
    let script = Script {
        name: "main.lsh",
        path: &path,
        source,
        floor: Level::Off,
        packages: crate::Mode::ReadOnly,
    };
    check_script(&script)
        .iter()
        .map(ToString::to_string)
        .collect()
}

fn with_module(module: &str) -> tempfile::TempDir {
    let directory = tempfile::tempdir().unwrap();
    fs::write(directory.path().join("lib.lsh"), module).unwrap();
    directory
}

const GREET: &str = "export function greet(name: string) {\n  echo \"hello $name\"\n}\n";

#[test]
fn a_strong_import_of_a_module_without_a_level_is_an_error_at_the_import() {
    let directory = with_module(GREET);

    assert_eq!(
        messages_in(directory.path(), &format!("# typed: strong\n{IMPORT}")),
        [
            "main.lsh:2:1: error: module \"./lib.lsh\" is not strict or strong; add `# typed: strict` to it"
        ]
    );
}

#[test]
fn a_strong_import_of_a_strict_or_strong_module_is_allowed() {
    for level in ["strict", "strong"] {
        let directory = with_module(&format!("# typed: {level}\n{GREET}"));

        assert_eq!(
            messages_in(directory.path(), &format!("# typed: strong\n{IMPORT}")),
            Vec::<String>::new()
        );
    }
}

#[test]
fn a_strong_import_of_a_missing_module_is_an_error() {
    let directory = tempfile::tempdir().unwrap();

    assert_eq!(
        messages_in(directory.path(), &format!("# typed: strong\n{IMPORT}")),
        ["main.lsh:2:1: error: cannot import \"./lib.lsh\": the file does not exist"]
    );
}

#[test]
fn a_strict_import_of_a_module_without_a_level_is_allowed() {
    let directory = with_module(GREET);

    assert_eq!(
        messages_in(directory.path(), &format!("# typed: strict\n{IMPORT}")),
        Vec::<String>::new()
    );
}

#[cfg(unix)]
#[test]
fn a_relative_import_starts_from_the_real_path_of_a_symlinked_script() {
    let directory = tempfile::tempdir().unwrap();
    let real = directory.path().join("real");
    let link = directory.path().join("link");
    fs::create_dir_all(&real).unwrap();
    fs::create_dir_all(&link).unwrap();
    fs::write(real.join("lib.lsh"), format!("# typed: strict\n{GREET}")).unwrap();
    fs::write(real.join("main.lsh"), format!("# typed: strong\n{IMPORT}")).unwrap();
    std::os::unix::fs::symlink(real.join("main.lsh"), link.join("main.lsh")).unwrap();

    assert_eq!(
        messages_in(&link, &format!("# typed: strong\n{IMPORT}")),
        Vec::<String>::new()
    );
}

#[test]
fn an_assignment_to_a_name_that_a_module_declares_is_not_a_new_name() {
    let directory = with_module("# typed: strict\nvar count: number = 0\n");

    assert_eq!(
        messages_in(
            directory.path(),
            "# typed: strict\nimport \"./lib.lsh\"\ncount=2\necho \"$count\"\n"
        ),
        Vec::<String>::new()
    );
}

#[test]
fn an_assignment_to_a_name_of_a_module_that_lsc_cannot_see_is_a_new_name() {
    let directory = with_module("# typed: strict\nsource ./settings.sh\n");

    assert_eq!(
        messages_in(
            directory.path(),
            "# typed: strict\nimport \"./lib.lsh\"\ncount=2\necho \"$count\"\n"
        ),
        ["main.lsh:3:1: error: `count` has no declared type; declare it with var or const"]
    );
}
