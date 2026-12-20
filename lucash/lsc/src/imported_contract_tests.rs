use std::{fs, path::Path};

use crate::{Level, Script, check_script};

const DEPLOY: &str = "export function deploy(host: string, replicas: number): boolean\n  requires replicas >= 1 && replicas <= 20\n  ensures status == 0\n{\n  echo \"$host\"\n}\n";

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

fn file_at(directory: &Path, name: &str) -> String {
    fs::canonicalize(directory.join(name))
        .unwrap()
        .display()
        .to_string()
}

#[test]
fn an_imported_contract_resolves_an_alias_that_its_module_imports() {
    let directory = directory_with(&[
        ("port.lsh", "export type Port = number\n"),
        (
            "net.lsh",
            "import { Port } from \"./port.lsh\"\nexport function open(port: Port): boolean\n  requires port > 0\n{\n}\n",
        ),
        ("main.lsh", "import { open } from \"./net.lsh\"\nopen 0\n"),
    ]);

    assert_eq!(
        messages_for(directory.path(), "main.lsh"),
        [format!(
            "main.lsh:2:1: error: call of `open` breaks `requires port > 0` ({}:3)",
            file_at(directory.path(), "net.lsh")
        )]
    );
}

#[test]
fn an_imported_contract_wins_over_a_local_function_of_the_same_name() {
    let directory = directory_with(&[
        ("deploy.lsh", DEPLOY),
        (
            "next.lsh",
            "import { deploy } from \"./deploy.lsh\"\nfunction deploy(host: string, replicas: number): boolean\n{\n  echo local\n}\ndeploy web1 0\n",
        ),
        (
            "inline.lsh",
            "import { deploy } from \"./deploy.lsh\"\nfunction deploy(host: string, replicas: number): boolean {\n  echo local\n}\ndeploy web1 0\n",
        ),
    ]);
    let deploy = file_at(directory.path(), "deploy.lsh");
    let message = "error: call of `deploy` breaks `requires replicas >= 1 && replicas <= 20`";

    assert_eq!(
        messages_for(directory.path(), "next.lsh"),
        [format!("next.lsh:6:1: {message} ({deploy}:2)")]
    );
    assert_eq!(
        messages_for(directory.path(), "inline.lsh"),
        [format!("inline.lsh:5:1: {message} ({deploy}:2)")]
    );
}

#[test]
fn a_declaration_file_compares_the_types_that_its_module_imports() {
    let directory = directory_with(&[
        ("port.lsh", "export type Port = number\n"),
        (
            "net.lsh",
            "import { Port } from \"./port.lsh\"\nexport function open(port: Port): boolean\n  requires port > 0\n{\n}\n",
        ),
        (
            "net.d.lsh",
            "export function open(port: number): boolean\n  requires port > 0\n",
        ),
    ]);

    assert_eq!(
        messages_for(directory.path(), "net.d.lsh"),
        Vec::<String>::new()
    );
}

#[test]
fn a_call_in_a_file_with_windows_line_endings_breaks_the_imported_contract() {
    let directory = directory_with(&[
        ("deploy.lsh", DEPLOY),
        (
            "main.lsh",
            "import { deploy } from \"./deploy.lsh\"\r\ndeploy web1 0\r\n",
        ),
    ]);

    assert_eq!(
        messages_for(directory.path(), "main.lsh"),
        [format!(
            "main.lsh:2:1: error: call of `deploy` breaks `requires replicas >= 1 && replicas <= 20` ({}:2)",
            file_at(directory.path(), "deploy.lsh")
        )]
    );
}
