use std::{fs, path::Path};

use crate::{Level, Script, check_script};

const GREET: &str = "export function greet(name: string) {\n  echo \"hello $name\"\n}\n";

const TIMER: &str = "export function wait_for(seconds: number) {\n  sleep \"$seconds\"\n}\n";

fn directory_with(files: &[(&str, &str)]) -> tempfile::TempDir {
    let directory = tempfile::tempdir().unwrap();
    for (name, contents) in files {
        fs::write(directory.path().join(name), contents).unwrap();
    }
    directory
}

fn messages_for(directory: &Path, name: &str) -> Vec<String> {
    let path = directory.join(name);
    let source = fs::read_to_string(&path).unwrap();
    check_script(&Script {
        name,
        path: &path,
        source: &source,
        floor: Level::Off,
        packages: crate::Mode::ReadOnly,
    })
    .iter()
    .map(ToString::to_string)
    .collect()
}

const STRONG_IMPORT: &str = "# typed: strong\nimport { greet } from \"./lib.lsh\"\ngreet world\n";

#[test]
fn a_strong_import_of_a_module_with_a_declaration_file_is_allowed() {
    let directory = directory_with(&[
        ("lib.lsh", GREET),
        ("lib.d.lsh", "export function greet(name: string)\n"),
        ("main.lsh", STRONG_IMPORT),
    ]);

    assert_eq!(
        messages_for(directory.path(), "main.lsh"),
        Vec::<String>::new()
    );
}

#[test]
fn a_strong_import_of_a_module_with_a_wrong_declaration_file_is_an_error() {
    let directory = directory_with(&[
        ("lib.lsh", GREET),
        ("lib.d.lsh", "export function greet(name: number)\n"),
        ("main.lsh", STRONG_IMPORT),
    ]);

    assert_eq!(
        messages_for(directory.path(), "main.lsh"),
        ["main.lsh:2:1: error: declaration file \"./lib.d.lsh\" has type errors; run lsc on it"]
    );
}

#[test]
fn each_line_of_a_declaration_file_that_is_not_a_declaration_is_an_error() {
    let directory = directory_with(&[
        ("lib.lsh", GREET),
        ("lib.d.lsh", "export function greet(name: string) {\n}\n"),
    ]);

    let message = "is not a declaration; a declaration has no body and no value";
    assert_eq!(
        messages_for(directory.path(), "lib.d.lsh"),
        [
            format!("lib.d.lsh:1:1: error: this line {message}"),
            format!("lib.d.lsh:2:1: error: this line {message}"),
        ]
    );
}

#[test]
fn a_declaration_of_a_name_that_the_module_does_not_export_is_an_error() {
    let directory = directory_with(&[
        ("lib.lsh", GREET),
        (
            "lib.d.lsh",
            "export function greet(name: string)\nexport const port: number\n",
        ),
    ]);

    assert_eq!(
        messages_for(directory.path(), "lib.d.lsh"),
        ["lib.d.lsh:2:1: error: the module lib.lsh does not export `port`"]
    );
}

#[test]
fn a_declared_signature_that_differs_from_the_module_is_an_error() {
    let directory = directory_with(&[
        ("lib.lsh", GREET),
        ("lib.d.lsh", "export function greet(name: number)\n"),
    ]);

    assert_eq!(
        messages_for(directory.path(), "lib.d.lsh"),
        [
            "lib.d.lsh:1:1: error: `greet` has the parameter types (string) in lib.lsh, but (number) here"
        ]
    );
}

#[test]
fn a_declaration_file_without_its_module_is_an_error() {
    let directory = directory_with(&[("lib.d.lsh", "export function greet(name: string)\n")]);

    assert_eq!(
        messages_for(directory.path(), "lib.d.lsh"),
        ["lib.d.lsh: error: the module lib.lsh does not exist"]
    );
}

#[test]
fn a_call_to_an_imported_function_is_checked_with_its_signature() {
    let directory = directory_with(&[
        ("timer.lsh", TIMER),
        (
            "main.lsh",
            "import { wait_for } from \"./timer.lsh\"\nwait_for soon\n",
        ),
    ]);

    assert_eq!(
        messages_for(directory.path(), "main.lsh"),
        [
            "main.lsh:2:10: error: argument 1 of `wait_for` must be a number, but \"soon\" is not a number"
        ]
    );
}

#[test]
fn a_call_to_a_renamed_or_namespace_import_is_checked_with_its_signature() {
    let directory = directory_with(&[
        ("timer.lsh", TIMER),
        (
            "main.lsh",
            "import { wait_for as pause } from \"./timer.lsh\"\nimport * as timer from \"./timer.lsh\"\npause soon\ntimer.wait_for later\n",
        ),
    ]);

    assert_eq!(
        messages_for(directory.path(), "main.lsh"),
        [
            "main.lsh:3:7: error: argument 1 of `pause` must be a number, but \"soon\" is not a number",
            "main.lsh:4:16: error: argument 1 of `timer.wait_for` must be a number, but \"later\" is not a number",
        ]
    );
}

#[test]
fn a_call_to_a_module_with_a_declaration_file_is_checked_with_its_signature() {
    let directory = directory_with(&[
        ("timer.lsh", TIMER),
        ("timer.d.lsh", "export function wait_for(seconds: number)\n"),
        (
            "main.lsh",
            "import { wait_for } from \"./timer.lsh\"\nwait_for soon\n",
        ),
    ]);

    assert_eq!(
        messages_for(directory.path(), "main.lsh"),
        [
            "main.lsh:2:10: error: argument 1 of `wait_for` must be a number, but \"soon\" is not a number"
        ]
    );
}

const NET: &str = "type Number = number\nexport type Port = Number\nexport function open(port: number) {\n  echo \"$port\"\n}\n";

#[test]
fn a_declared_alias_agrees_with_the_alias_of_the_module_after_resolution() {
    let directory = directory_with(&[
        ("net.lsh", NET),
        (
            "net.d.lsh",
            "export type Port = number\nexport function open(port: Port)\n",
        ),
    ]);

    assert_eq!(
        messages_for(directory.path(), "net.d.lsh"),
        Vec::<String>::new()
    );
}

#[test]
fn a_declared_alias_with_another_type_than_the_module_is_an_error() {
    let directory = directory_with(&[
        ("net.lsh", NET),
        (
            "net.d.lsh",
            "export type Port = string\nexport type Host = string\n",
        ),
    ]);

    assert_eq!(
        messages_for(directory.path(), "net.d.lsh"),
        [
            "net.d.lsh:1:1: error: `Port` is the type number in net.lsh, but string here",
            "net.d.lsh:2:1: error: the module net.lsh does not export `Host`"
        ]
    );
}
