use std::{fs, path::Path};

use crate::{Level, Script, check, check_script};

fn messages(source: &str) -> Vec<String> {
    check("deploy.lsh", source)
        .iter()
        .map(ToString::to_string)
        .collect()
}

fn none() -> Vec<String> {
    Vec::new()
}

#[test]
fn a_literal_argument_is_checked_against_a_boolean_parameter() {
    let source =
        "function deploy(verbose: boolean) {\n  echo \"$verbose\"\n}\ndeploy true\ndeploy yes\n";

    assert_eq!(
        messages(source),
        [
            "deploy.lsh:5:8: error: argument 1 of `deploy` must be a boolean, but \"yes\" is not a boolean"
        ]
    );
}

#[test]
fn a_literal_argument_is_checked_against_a_literal_union() {
    let source = "function run(stage: \"build\" | \"deploy\") {\n  echo \"$stage\"\n}\nrun deploy\nrun test\n";

    assert_eq!(
        messages(source),
        [
            "deploy.lsh:5:5: error: argument 1 of `run` must be \"build\" | \"deploy\", but \"test\" is not \"build\" | \"deploy\""
        ]
    );
}

#[test]
fn a_literal_argument_for_an_array_parameter_must_be_json_of_its_shape() {
    let source = "function open(ports: number[]) {\n  echo \"${ports[0]}\"\n}\nopen \"[80, 443]\"\nopen 80,443\nopen '[\"80\"]'\n";

    assert_eq!(
        messages(source),
        [
            "deploy.lsh:5:6: error: argument 1 of `open` must be a number[], but \"80,443\" is not JSON text",
            "deploy.lsh:6:6: error: argument 1 of `open` must be a number[], but \"[\"80\"]\" is not a number[]"
        ]
    );
}

#[test]
fn a_parameter_type_that_takes_all_text_takes_each_literal() {
    let source = "function show(a: string | number, b: any, c: unknown) {\n  echo \"$a $b $c\"\n}\nshow x y z\n";

    assert_eq!(messages(source), none());
}

#[test]
fn the_arguments_of_a_rest_parameter_are_not_checked() {
    let source =
        "function run(times: number, ...words: string[]) {\n  echo \"$times\"\n}\nrun 2 a b\n";

    assert_eq!(messages(source), none());
}

#[test]
fn an_optional_parameter_is_checked_when_the_call_gives_it() {
    let source =
        "function check(verbose?: boolean) {\n  echo \"$verbose\"\n}\ncheck\ncheck maybe\n";

    assert_eq!(
        messages(source),
        [
            "deploy.lsh:5:7: error: argument 1 of `check` must be a boolean, but \"maybe\" is not a boolean"
        ]
    );
}

#[test]
fn an_alias_of_the_file_gives_the_type_of_a_parameter() {
    let source =
        "type Port = number\nfunction open(port: Port) {\n  echo \"$port\"\n}\nopen http\n";

    assert_eq!(
        messages(source),
        [
            "deploy.lsh:5:6: error: argument 1 of `open` must be a number, but \"http\" is not a number"
        ]
    );
}

#[test]
fn a_literal_value_of_a_typed_declaration_is_checked_against_its_alias() {
    let source = "type Stage = \"build\" | \"deploy\"\ndeclare stage: Stage = build\nstage=test\ndeclare hosts: string[] = '[\"web1\"]'\n";

    assert_eq!(
        messages(source),
        [
            "deploy.lsh:3:1: error: `stage` must be \"build\" | \"deploy\", but \"test\" is not \"build\" | \"deploy\""
        ]
    );
}

#[test]
fn a_type_name_without_an_alias_is_an_error() {
    let source = "type Port = number\ndeclare port: Prot = 80\nfunction open(target: Record<string, Hots>) {\n  echo hi\n}\n";

    assert_eq!(
        messages(source),
        [
            "deploy.lsh:2:15: error: unknown type `Prot`",
            "deploy.lsh:3:38: error: unknown type `Hots`"
        ]
    );
}

#[test]
fn a_file_that_sources_another_file_can_use_its_aliases() {
    let source = "source ./types.lsh\ndeclare port: Port = 80\n";

    assert_eq!(messages(source), none());
}

#[test]
fn an_alias_needs_a_name_that_is_not_built_in_and_types_that_exist() {
    let source = "type string = number\ntype Ports = Port[]\ntype Port = number\n";

    assert_eq!(
        messages(source),
        [
            "deploy.lsh:1:6: error: `string` is a built-in type, so it cannot be the name of an alias",
            "deploy.lsh:2:14: error: unknown type `Port`"
        ]
    );
}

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

const NET: &str = "type Number = number\nexport type Port = Number\ntype Secret = \"x\"\nexport function open(port: Port) {\n  echo \"$port\"\n}\n";

#[test]
fn an_import_binds_the_exported_aliases_of_a_module() {
    let directory = tempfile::tempdir().unwrap();
    fs::write(directory.path().join("net.lsh"), NET).unwrap();
    let source = "import { Port, open } from \"./net.lsh\"\nimport * as net from \"./net.lsh\"\ndeclare first: Port = http\ndeclare second: net.Port = 22\nopen ssh\ndeclare third: Secret = x\n";

    assert_eq!(
        messages_in(directory.path(), source),
        [
            "main.lsh:3:1: error: `first` must be a number, but \"http\" is not a number",
            "main.lsh:5:6: error: argument 1 of `open` must be a number, but \"ssh\" is not a number",
            "main.lsh:6:16: error: unknown type `Secret`"
        ]
    );
}

#[test]
fn a_literal_argument_for_an_object_parameter_is_json_with_its_fields() {
    let source = "function connect(server: { host: string; up: boolean; note: null }) {\n  echo hi\n}\nconnect '{\"host\": \"web1\", \"up\": true, \"note\": null}'\nconnect '{\"host\": 1}'\n";

    assert_eq!(
        messages(source),
        [
            "deploy.lsh:5:9: error: argument 1 of `connect` must be a { host: string; up: boolean; note: null }, but \"{\"host\": 1}\" is not a { host: string; up: boolean; note: null }"
        ]
    );
}
