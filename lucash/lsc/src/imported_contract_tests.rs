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
fn an_imported_contract_resolves_an_alias_through_a_deep_chain() {
    let directory = tempfile::tempdir().unwrap();
    fs::write(directory.path().join("m0.lsh"), "export type T0 = number\n").unwrap();
    for index in 1..18 {
        fs::write(
            directory.path().join(format!("m{index}.lsh")),
            format!(
                "import {{ T{} }} from \"./m{}.lsh\"\nexport type T{index} = T{}\n",
                index - 1,
                index - 1,
                index - 1
            ),
        )
        .unwrap();
    }
    fs::write(
        directory.path().join("m18.lsh"),
        "import { T17 } from \"./m17.lsh\"\nexport type T18 = T17\nexport function open(port: T18): boolean\n  requires port > 0\n{\n}\n",
    )
    .unwrap();
    fs::write(
        directory.path().join("main.lsh"),
        "import { open } from \"./m18.lsh\"\nopen 0\n",
    )
    .unwrap();

    assert_eq!(
        messages_for(directory.path(), "main.lsh"),
        [format!(
            "main.lsh:2:1: error: call of `open` breaks `requires port > 0` ({}:4)",
            file_at(directory.path(), "m18.lsh")
        )]
    );
}

#[test]
fn an_imported_contract_resolves_shared_aliases_from_two_imports() {
    let directory = directory_with(&[
        ("ports.lsh", "export type Port = number\n"),
        (
            "a.lsh",
            "import { Port } from \"./ports.lsh\"\nexport function open(port: Port): boolean\n  requires port > 0\n{\n}\n",
        ),
        (
            "b.lsh",
            "import { Port } from \"./ports.lsh\"\nexport function close(port: Port): boolean\n  requires port > 0\n{\n}\n",
        ),
        (
            "main.lsh",
            "import { open } from \"./a.lsh\"\nimport { close } from \"./b.lsh\"\nopen 0\n",
        ),
    ]);

    assert_eq!(
        messages_for(directory.path(), "main.lsh"),
        [format!(
            "main.lsh:3:1: error: call of `open` breaks `requires port > 0` ({}:3)",
            file_at(directory.path(), "a.lsh")
        )]
    );
}

#[test]
fn an_imported_contract_resolves_an_alias_across_an_import_cycle() {
    let directory = directory_with(&[
        (
            "a.lsh",
            "import { Port } from \"./b.lsh\"\nexport type Limit = Port\nexport function open(limit: Limit): boolean\n  requires limit > 0\n{\n}\n",
        ),
        (
            "b.lsh",
            "import { Limit } from \"./a.lsh\"\nexport type Port = number\n",
        ),
        ("main.lsh", "import { open } from \"./a.lsh\"\nopen 0\n"),
    ]);

    assert_eq!(
        messages_for(directory.path(), "main.lsh"),
        [format!(
            "main.lsh:2:1: error: call of `open` breaks `requires limit > 0` ({}:4)",
            file_at(directory.path(), "a.lsh")
        )]
    );
}

#[test]
fn a_zero_argument_contract_is_checked_with_windows_line_endings() {
    let directory = directory_with(&[
        (
            "ok.lsh",
            "export function ok(): boolean\n  requires 1 == 2\n{\n}\n",
        ),
        ("main.lsh", "import { ok } from \"./ok.lsh\"\r\nok\r\n"),
    ]);

    assert_eq!(
        messages_for(directory.path(), "main.lsh"),
        [format!(
            "main.lsh:2:1: error: call of `ok` breaks `requires 1 == 2` ({}:2)",
            file_at(directory.path(), "ok.lsh")
        )]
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

#[cfg(unix)]
#[test]
fn a_link_uses_its_own_declaration_and_reports_the_real_module() {
    let directory = directory_with(&[
        ("module.lsh", DEPLOY),
        ("link.d.lsh", DEPLOY.split_once('{').unwrap().0),
        (
            "main.lsh",
            "# typed: strong\nimport { deploy } from \"./link.lsh\"\ndeploy host 0\n",
        ),
    ]);
    let folder = directory.path();
    std::os::unix::fs::symlink("module.lsh", folder.join("link.lsh")).unwrap();
    assert_eq!(
        messages_for(folder, "main.lsh"),
        [format!(
            "main.lsh:3:1: error: call of `deploy` breaks `requires replicas >= 1 && replicas <= 20` ({}:2)",
            file_at(folder, "module.lsh")
        )]
    );
}

#[test]
fn clauses_match_parameter_positions_without_renaming_strings_or_members() {
    let module = r#"export function fits(first: string, second: string): boolean
  requires first.length > 0 && second != "first"
  ensures result == ("$first" == second)
{
  return 0
}
"#;
    let declaration = r#"export function fits(second: string, length: string): boolean
  requires second.length > 0 && length != "first"
  ensures result == ("$second" == length)
"#;
    let directory = directory_with(&[("lib.lsh", module), ("lib.d.lsh", declaration)]);
    let folder = directory.path();
    let errors = messages_for(folder, "lib.d.lsh");
    assert!(errors.is_empty(), "{errors:?}");
    for changed in [
        declaration.replace("second.length", "length.length"),
        declaration.replace("\"first\"", "\"second\""),
        declaration.replace("$second", "$length"),
    ] {
        fs::write(folder.join("lib.d.lsh"), changed).unwrap();
        assert_eq!(messages_for(folder, "lib.d.lsh").len(), 1);
    }
}
