use crate::translate;

#[test]
fn a_line_of_plain_bash_stays_the_same() {
    let source = "check() {\n  curl -sf \"http://$1:$2/health\"\n}\n";

    assert_eq!(translate(source), source);
}

#[test]
fn a_typed_signature_becomes_a_bash_function_that_binds_each_parameter() {
    let source = "function greet(name: string, place: string): boolean {\n  echo \"$name\"\n}\n";

    assert_eq!(
        translate(source),
        "__lucash_signature_define greet name 'string' required '' place 'string' required ''; function greet { __lucash_local name=\"$1\" place=\"$2\";\n  echo \"$name\"\n}\n"
    );
}

#[test]
fn an_untyped_bash_function_with_the_function_keyword_stays_the_same() {
    let source = "function check() {\n  true\n}\n";

    assert_eq!(translate(source), source);
}

#[test]
#[expect(
    clippy::literal_string_with_formatting_args,
    reason = "the text is bash, where `${2:-home}` is a positional parameter"
)]
fn a_parameter_with_a_default_binds_the_default_when_the_argument_is_missing_or_empty() {
    let source = "function greet(name: string, place: string = home) {\n";

    assert_eq!(
        translate(source),
        "__lucash_signature_define greet name 'string' required '' place 'string' default 'home'; function greet { __lucash_local name=\"$1\" place=\"${2:-home}\";\n"
    );
}

#[test]
fn a_number_parameter_checks_its_argument_at_the_call() {
    let source = "function wait(seconds: number) {\n";

    assert_eq!(
        translate(source),
        "__lucash_signature_define wait seconds 'number' required ''; function wait { __lucash_local seconds=\"$1\"; \
         __lucash_check_argument wait 1 seconds 'number' \"${BASH_SOURCE[1]:-$0}\" \"${BASH_LINENO[0]}\" || return 2;\n"
    );
}

#[test]
fn a_const_declaration_becomes_a_call_to_the_declare_builtin() {
    let source = "const hosts: string[] = [\"web1\", \"web2\", \"db1\"]\n";

    assert_eq!(
        translate(source),
        "__lucash_declare const hosts 'string[]' '[\"web1\", \"web2\", \"db1\"]' \
         \"${BASH_SOURCE[0]:-$0}\" \"$LINENO\"\n"
    );
}

#[test]
fn a_single_quote_in_a_declaration_is_escaped_for_bash() {
    let source = "const greeting = \"it's\"\n";

    assert_eq!(
        translate(source),
        "__lucash_declare const greeting '' '\"it'\\''s\"' \"${BASH_SOURCE[0]:-$0}\" \"$LINENO\"\n"
    );
}

#[test]
fn a_command_named_const_without_an_assignment_stays_bash() {
    let source = "const --help\n";

    assert_eq!(translate(source), source);
}

#[test]
fn typed_functions_lists_each_typed_signature_with_its_parameter_types() {
    let source = "function check(host: string, port: number = 80): boolean {\n}\nplain() {\n}\n";

    assert_eq!(
        crate::typed_functions(source),
        vec![crate::TypedFunction {
            name: String::from("check"),
            parameter_types: vec![String::from("string"), String::from("number")],
            takes_empty: vec![false, true],
        }]
    );
}

#[test]
fn typed_functions_lists_an_exported_typed_signature() {
    let source = "export function greet(name: string) {\n}\n";

    assert_eq!(
        crate::typed_functions(source),
        vec![crate::TypedFunction {
            name: String::from("greet"),
            parameter_types: vec![String::from("string")],
            takes_empty: vec![false],
        }]
    );
}

#[test]
fn a_session_keeps_the_return_type_of_each_typed_function() {
    crate::translate_in_session(
        "function session_port(name: string): number {\n  echo 80\n}\nfunction session_log(text: string) {\n  echo \"$text\"\n}\n",
    );

    assert_eq!(
        crate::session::return_type("session_port").as_deref(),
        Some("number")
    );
    assert_eq!(
        crate::session::return_type("session_log").as_deref(),
        Some("")
    );
    assert_eq!(crate::session::return_type("session_missing"), None);
}
