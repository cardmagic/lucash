use std::{fs, path::Path};

use crate::{Level, Script, check_script};

const DEPLOY: &str = "export function deploy(host: string, replicas: number): boolean\n  requires replicas >= 1 && replicas <= 20\n  ensures status == 0\n{\n  echo \"$host\"\n}\n";

const DECLARATION: &str = "export function deploy(host: string, replicas: number): boolean\n  requires replicas >= 1 && replicas <= 20\n  ensures status == 0\n";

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

fn declaration_with(declaration: &str) -> tempfile::TempDir {
    directory_with(&[("deploy.lsh", DEPLOY), ("deploy.d.lsh", declaration)])
}

fn file_at(directory: &Path, name: &str) -> String {
    fs::canonicalize(directory.join(name))
        .unwrap()
        .display()
        .to_string()
}

#[test]
fn a_declaration_file_can_hold_the_clauses_of_its_function() {
    let directory = declaration_with(DECLARATION);

    assert_eq!(
        messages_for(directory.path(), "deploy.d.lsh"),
        Vec::<String>::new()
    );
}

#[test]
fn a_declaration_that_omits_clauses_is_an_error() {
    let directory =
        declaration_with("export function deploy(host: string, replicas: number): boolean\n");

    assert_eq!(
        messages_for(directory.path(), "deploy.d.lsh"),
        [
            "deploy.d.lsh:1:1: error: `deploy` has the clauses `requires replicas >= 1 && replicas <= 20`, `ensures status == 0` in deploy.lsh, but no clauses here"
        ]
    );
}

#[test]
fn a_declaration_that_adds_clauses_to_a_module_without_clauses_is_an_error() {
    let directory = directory_with(&[
        (
            "deploy.lsh",
            "export function deploy(host: string, replicas: number): boolean\n{\n  echo \"$host\"\n}\n",
        ),
        (
            "deploy.d.lsh",
            "export function deploy(host: string, replicas: number): boolean\n  requires replicas >= 1\n",
        ),
    ]);

    assert_eq!(
        messages_for(directory.path(), "deploy.d.lsh"),
        [
            "deploy.d.lsh:1:1: error: `deploy` has no clauses in deploy.lsh, but the clauses `requires replicas >= 1` here"
        ]
    );
}

#[test]
fn a_declared_clause_that_differs_from_the_module_is_an_error() {
    let directory = declaration_with(
        "export function deploy(host: string, replicas: number): boolean\n  requires replicas >= 2 && replicas <= 20\n  ensures status == 0\n",
    );

    assert_eq!(
        messages_for(directory.path(), "deploy.d.lsh"),
        [
            "deploy.d.lsh:1:1: error: `deploy` has the clauses `requires replicas >= 1 && replicas <= 20`, `ensures status == 0` in deploy.lsh, but `requires replicas >= 2 && replicas <= 20`, `ensures status == 0` here"
        ]
    );
}

#[test]
fn clauses_that_differ_only_in_the_spaces_of_a_string_are_an_error() {
    let directory = directory_with(&[
        (
            "deploy.lsh",
            "export function deploy(host: string): boolean\n  requires host == \"a  b\"\n{\n  echo \"$host\"\n}\n",
        ),
        (
            "deploy.d.lsh",
            "export function deploy(host: string): boolean\n  requires host == \"a b\"\n",
        ),
    ]);

    assert_eq!(
        messages_for(directory.path(), "deploy.d.lsh"),
        [
            "deploy.d.lsh:1:1: error: `deploy` has the clauses `requires host == \"a  b\"` in deploy.lsh, but `requires host == \"a b\"` here"
        ]
    );
}

#[test]
fn an_imported_contract_resolves_the_aliases_of_its_module() {
    let directory = directory_with(&[
        (
            "deploy.lsh",
            "export type Replicas = number\nexport function deploy(replicas: Replicas): boolean\n  requires replicas >= 1\n{\n  echo \"$replicas\"\n}\n",
        ),
        (
            "main.lsh",
            "import { deploy } from \"./deploy.lsh\"\ndeploy 0\n",
        ),
    ]);

    assert_eq!(
        messages_for(directory.path(), "main.lsh"),
        [format!(
            "main.lsh:2:1: error: call of `deploy` breaks `requires replicas >= 1` ({}:3)",
            file_at(directory.path(), "deploy.lsh")
        )]
    );
}

#[test]
fn a_declared_clause_is_checked_for_names() {
    let directory = directory_with(&[
        (
            "deploy.lsh",
            "export function deploy(host: string, replicas: number): boolean\n  requires limit > 0\n{\n}\n",
        ),
        (
            "deploy.d.lsh",
            "export function deploy(host: string, replicas: number): boolean\n  requires limit > 0\n",
        ),
    ]);

    assert_eq!(
        messages_for(directory.path(), "deploy.d.lsh"),
        ["deploy.d.lsh:2:12: error: `limit` is not a parameter of `deploy`"]
    );
}

#[test]
fn a_call_to_an_imported_function_is_checked_with_its_contract() {
    let directory = directory_with(&[
        ("deploy.lsh", DEPLOY),
        (
            "main.lsh",
            "import { deploy } from \"./deploy.lsh\"\ndeploy web1 0\n",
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

#[test]
fn a_renamed_or_namespace_import_is_checked_with_its_contract() {
    let directory = directory_with(&[
        ("deploy.lsh", DEPLOY),
        (
            "main.lsh",
            "import { deploy as send } from \"./deploy.lsh\"\nimport * as ops from \"./deploy.lsh\"\nsend web1 0\nops.deploy web1 0\n",
        ),
    ]);

    let deploy = file_at(directory.path(), "deploy.lsh");
    assert_eq!(
        messages_for(directory.path(), "main.lsh"),
        [
            format!(
                "main.lsh:3:1: error: call of `send` breaks `requires replicas >= 1 && replicas <= 20` ({deploy}:2)"
            ),
            format!(
                "main.lsh:4:1: error: call of `ops.deploy` breaks `requires replicas >= 1 && replicas <= 20` ({deploy}:2)"
            ),
        ]
    );
}

#[test]
fn a_strong_import_allows_a_declaration_file_with_clauses() {
    let directory = directory_with(&[
        ("deploy.lsh", DEPLOY),
        ("deploy.d.lsh", DECLARATION),
        (
            "main.lsh",
            "# typed: strong\nimport { deploy } from \"./deploy.lsh\"\ndeploy web1 3\n",
        ),
    ]);

    assert_eq!(
        messages_for(directory.path(), "main.lsh"),
        Vec::<String>::new()
    );
}

#[test]
fn a_strong_import_checks_the_clauses_of_a_declaration_file() {
    let directory = directory_with(&[
        ("deploy.lsh", DEPLOY),
        (
            "deploy.d.lsh",
            "export function deploy(host: string, replicas: number): boolean\n",
        ),
        (
            "main.lsh",
            "# typed: strong\nimport { deploy } from \"./deploy.lsh\"\ndeploy web1 3\n",
        ),
    ]);

    assert_eq!(
        messages_for(directory.path(), "main.lsh"),
        ["main.lsh:2:1: error: declaration file \"./deploy.d.lsh\" has type errors; run lsc on it"]
    );
}

#[test]
fn a_declaration_with_the_clauses_in_another_order_is_an_error() {
    let directory = declaration_with(
        "export function deploy(host: string, replicas: number): boolean\n  ensures status == 0\n  requires replicas >= 1 && replicas <= 20\n",
    );

    assert_eq!(
        messages_for(directory.path(), "deploy.d.lsh"),
        [
            "deploy.d.lsh:1:1: error: `deploy` has the clauses `requires replicas >= 1 && replicas <= 20`, `ensures status == 0` in deploy.lsh, but `ensures status == 0`, `requires replicas >= 1 && replicas <= 20` here"
        ]
    );
}

#[test]
fn a_declaration_with_an_extra_clause_is_an_error() {
    let directory = declaration_with(
        "export function deploy(host: string, replicas: number): boolean\n  requires replicas >= 1 && replicas <= 20\n  ensures status == 0\n  requires host != \"\"\n",
    );

    assert_eq!(
        messages_for(directory.path(), "deploy.d.lsh"),
        [
            "deploy.d.lsh:1:1: error: `deploy` has the clauses `requires replicas >= 1 && replicas <= 20`, `ensures status == 0` in deploy.lsh, but `requires replicas >= 1 && replicas <= 20`, `ensures status == 0`, `requires host != \"\"` here"
        ]
    );
}

#[test]
fn a_declared_ensures_clause_is_checked_for_outcome_names() {
    let clause = "  ensures status == 0 && limit > 0\n";
    let directory = directory_with(&[
        (
            "deploy.lsh",
            &format!("export function deploy(host: string): boolean\n{clause}{{\n}}\n"),
        ),
        (
            "deploy.d.lsh",
            &format!("export function deploy(host: string): boolean\n{clause}"),
        ),
    ]);

    assert_eq!(
        messages_for(directory.path(), "deploy.d.lsh"),
        ["deploy.d.lsh:2:11: error: `limit` is not a parameter of `deploy`"]
    );
}

#[test]
fn a_declaration_file_with_windows_line_endings_holds_the_clauses_of_its_function() {
    let declaration = DECLARATION.replace('\n', "\r\n");
    let directory = declaration_with(&declaration);

    assert_eq!(
        messages_for(directory.path(), "deploy.d.lsh"),
        Vec::<String>::new()
    );
}
