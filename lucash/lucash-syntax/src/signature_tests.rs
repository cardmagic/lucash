use crate::{TypedFunction, translate, typed_functions};

#[test]
fn a_typed_signature_without_parameters_binds_nothing() {
    let source = "function cleanup(): boolean {\n  echo cleanup\n}\n";

    assert_eq!(
        translate(source),
        "__lucash_signature_define cleanup; function cleanup {\n  echo cleanup\n}\n"
    );
}

#[test]
fn a_one_line_typed_signature_without_parameters_keeps_its_body() {
    let source = "function cleanup(): boolean { echo cleanup; }\n";

    assert_eq!(
        translate(source),
        "__lucash_signature_define cleanup; function cleanup { echo cleanup; }\n"
    );
}

#[test]
fn a_typed_function_name_can_have_a_hyphen() {
    let source = "function deploy-web(host: string) {\n";

    assert_eq!(
        translate(source),
        "__lucash_signature_define deploy-web host 'string' required ''; function deploy-web { __lucash_local host=\"$1\";\n"
    );
}

#[test]
fn a_parameter_name_with_a_hyphen_stays_bash() {
    let source = "function check(host-name: string) {\n";

    assert_eq!(translate(source), source);
}

#[test]
fn a_rest_parameter_binds_the_remaining_arguments_as_an_array() {
    let source = "function run(first: string, ...others: string[]) {\n";

    assert_eq!(
        translate(source),
        "__lucash_signature_define run first 'string' required '' others 'string[]' rest ''; function run { __lucash_local first=\"$1\" others=(\"${@:2}\");\n"
    );
}

#[test]
fn a_rest_parameter_before_another_parameter_stays_bash() {
    let source = "function run(...others: string[], last: string) {\n";

    assert_eq!(translate(source), source);
}

#[test]
fn a_rest_parameter_that_is_not_a_string_array_stays_bash() {
    let source = "function run(...ports: number[]) {\n";

    assert_eq!(translate(source), source);
}

#[test]
fn typed_functions_lists_a_function_without_parameters_and_a_rest_parameter() {
    let source = "function cleanup(): boolean {\n}\nfunction run(...others: string[]) {\n}\n";

    assert_eq!(
        typed_functions(source),
        vec![
            TypedFunction {
                name: String::from("cleanup"),
                parameter_types: Vec::new(),
                takes_empty: Vec::new(),
            },
            TypedFunction {
                name: String::from("run"),
                parameter_types: vec![String::from("...string[]")],
                takes_empty: vec![false],
            },
        ]
    );
}

#[test]
fn a_clause_on_the_line_of_the_signature_stays_bash() {
    let requires = "function check(level: number): boolean requires level > 0 {\n";
    let ensures = "function check(level: number): boolean ensures status == 0 {\n";

    assert_eq!(translate(requires), requires);
    assert_eq!(translate(ensures), ensures);
    assert_eq!(typed_functions(requires), Vec::new());
}

#[test]
fn a_return_type_with_a_space_inside_its_brackets_still_translates() {
    let source = "function check(level: number): Record<string, number> {\n";

    assert_eq!(
        translate(source),
        "__lucash_signature_define check level 'number' required ''; function check { __lucash_local level=\"$1\"; __lucash_check_argument check 1 level 'number' \"${BASH_SOURCE[1]:-$0}\" \"${BASH_LINENO[0]}\" || return 2;\n"
    );
}

const LOCATION: &str = "\"${BASH_SOURCE[1]:-$0}\" \"${BASH_LINENO[0]}\" || return 2;";

fn check(function: &str, position: usize, name: &str, type_text: &str) -> String {
    format!(" __lucash_check_argument {function} {position} {name} '{type_text}' {LOCATION}")
}

#[test]
fn each_parameter_type_that_does_not_take_all_text_gets_a_check() {
    let source = "function deploy(host: string, port: number, verbose: boolean) {\n";

    assert_eq!(
        translate(source),
        format!(
            "__lucash_signature_define deploy host 'string' required '' port 'number' required '' verbose 'boolean' required ''; function deploy {{ __lucash_local host=\"$1\" port=\"$2\" verbose=\"$3\";{}{}\n",
            check("deploy", 2, "port", "number"),
            check("deploy", 3, "verbose", "boolean")
        )
    );
}

#[test]
fn a_string_any_or_unknown_parameter_gets_no_check() {
    let source = "function show(a: string, b: any, c: unknown, d: string | number) {\n";

    assert_eq!(
        translate(source),
        "__lucash_signature_define show a 'string' required '' b 'any' required '' c 'unknown' required '' d 'string | number' required ''; function show { __lucash_local a=\"$1\" b=\"$2\" c=\"$3\" d=\"$4\";\n"
    );
}

#[test]
fn a_parameter_type_can_hold_commas_parentheses_and_braces() {
    let source = "function deploy(ports: Record<string, number>, hosts: (\"web1\" | \"db1\")[], target: { host: string, port?: number }) {\n";

    assert_eq!(
        translate(source),
        format!(
            "__lucash_signature_define deploy ports 'Record<string, number>' required '' hosts '(\"web1\" | \"db1\")[]' required '' target '{{ host: string; port?: number }}' required ''; function deploy {{ __lucash_local ports=\"$1\" hosts=\"$2\" target=\"$3\";{}{}{}\n",
            check("deploy", 1, "ports", "Record<string, number>"),
            check("deploy", 2, "hosts", "(\"web1\" | \"db1\")[]"),
            check("deploy", 3, "target", "{ host: string; port?: number }")
        )
    );
}

#[test]
fn a_literal_type_with_a_quote_is_quoted_for_bash() {
    let source = "function greet(word: \"it's\") {\n";

    assert_eq!(
        translate(source),
        format!(
            "__lucash_signature_define greet word '\"it'\\''s\"' required ''; function greet {{ __lucash_local word=\"$1\"; __lucash_check_argument greet 1 word '\"it'\\''s\"' {LOCATION}\n"
        )
    );
}

#[test]
fn an_optional_parameter_gets_a_check_only_with_an_argument_that_is_not_empty() {
    let source = "function check(host: string, verbose?: boolean) {\n";

    assert_eq!(
        translate(source),
        format!(
            "__lucash_signature_define check host 'string' required '' verbose 'boolean' optional ''; function check {{ __lucash_local host=\"$1\" verbose=\"${{2-}}\"; [[ -z \"$verbose\" ]] ||{}\n",
            check("check", 2, "verbose", "boolean")
        )
    );
}

#[test]
fn an_optional_parameter_with_a_default_stays_bash() {
    let source = "function check(port?: number = 80) {\n";

    assert_eq!(translate(source), source);
}

#[test]
fn a_parameter_type_that_does_not_parse_stays_bash() {
    let source = "function check(port: Map<string, number>) {\n";

    assert_eq!(translate(source), source);
}

#[test]
fn an_object_return_type_ends_before_the_brace_of_the_body() {
    let source = "function status(): { ok: boolean } {\n";

    assert_eq!(
        translate(source),
        "__lucash_signature_define status; function status {\n"
    );
    assert_eq!(
        crate::return_types(source),
        vec![(String::from("status"), String::from("{ ok: boolean }"))]
    );
}

#[test]
fn typed_functions_lists_the_canonical_text_of_each_parameter_type() {
    let source = "function deploy(mode: 'a'|'b', verbose?: boolean) {\n}\n";

    assert_eq!(
        typed_functions(source),
        vec![TypedFunction {
            name: String::from("deploy"),
            parameter_types: vec![String::from("\"a\" | \"b\""), String::from("boolean")],
            takes_empty: vec![false, true],
        }]
    );
}
