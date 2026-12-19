use crate::translate;

const LOCATION: &str = "\"${BASH_SOURCE[0]:-$0}\" \"$LINENO\"";

#[test]
fn a_named_import_becomes_a_call_to_the_import_builtin() {
    assert_eq!(
        translate("import { greet } from \"./lib/greet.lsh\"\n"),
        format!("__lucash_import {LOCATION} './lib/greet.lsh' named greet\n")
    );
}

#[test]
fn a_named_import_can_rename_with_as() {
    assert_eq!(
        translate("import { greet, check as check_host } from \"./hosts.lsh\"\n"),
        format!("__lucash_import {LOCATION} './hosts.lsh' named greet check:check_host\n")
    );
}

#[test]
fn a_namespace_import_becomes_a_call_with_the_namespace_name() {
    assert_eq!(
        translate("import * as hosts from \"./hosts.lsh\"\n"),
        format!("__lucash_import {LOCATION} './hosts.lsh' namespace hosts\n")
    );
}

#[test]
fn an_exported_typed_function_also_calls_the_export_builtin() {
    let translated = translate("export function greet(name: string) {\n  echo \"$name\"\n}\n");

    assert!(
        translated.starts_with("__lucash_export greet; function greet { local name=\"$1\";\n"),
        "{translated}"
    );
}

#[test]
fn an_exported_const_also_calls_the_export_builtin() {
    assert_eq!(
        translate("export const port: number = 80\n"),
        format!("__lucash_declare const port 'number' '80' {LOCATION}; __lucash_export port\n")
    );
}

#[test]
fn an_import_without_from_stays_bash() {
    let source = "import screenshot.png\n";

    assert_eq!(translate(source), source);
}

#[test]
fn a_bash_export_stays_bash() {
    let source = "export PATH=\"$HOME/bin:$PATH\"\n";

    assert_eq!(translate(source), source);
}
