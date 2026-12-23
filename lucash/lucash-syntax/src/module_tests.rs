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
        translated.starts_with(
            "__lucash_export greet; __lucash_signature_define greet name 'string' required ''; function greet { __lucash_local name=\"$1\";\n"
        ),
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

#[test]
fn a_named_import_can_name_a_function_with_a_hyphen() {
    assert_eq!(
        translate("import { deploy-web, check as check-host } from \"./hosts.lsh\"\n"),
        format!("__lucash_import {LOCATION} './hosts.lsh' named deploy-web check:check-host\n")
    );
}

#[test]
fn an_import_of_a_path_alone_binds_no_names() {
    assert_eq!(
        translate("import \"./settings.lsh\"\n"),
        format!("__lucash_import {LOCATION} './settings.lsh' named\n")
    );
    assert_eq!(
        translate("import \"../shared/settings.lsh\"\n"),
        format!("__lucash_import {LOCATION} '../shared/settings.lsh' named\n")
    );
}

#[test]
fn an_import_of_a_package_alone_binds_no_names() {
    assert_eq!(
        translate("import \"gh:acme/settings@^1\"\n"),
        format!("__lucash_import {LOCATION} 'gh:acme/settings@^1' named\n")
    );
    assert_eq!(
        translate("import \"git:repo.example.com/team/settings@~2.1\"\n"),
        format!("__lucash_import {LOCATION} 'git:repo.example.com/team/settings@~2.1' named\n")
    );
}

#[test]
fn an_import_of_a_path_that_is_not_a_relative_lsh_file_stays_bash() {
    for source in [
        "import \"shot.png\"\n",
        "import \"./shot.png\"\n",
        "import \"settings.lsh\"\n",
        "import \"gh.png\"\n",
    ] {
        assert_eq!(translate(source), source);
    }
}
