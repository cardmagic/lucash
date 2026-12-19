use crate::translate;

#[test]
fn a_line_of_plain_bash_stays_the_same() {
    let source = "check() {\n  curl -sf \"http://$1:$2/health\"\n}\n";

    assert_eq!(translate(source), source);
}

#[test]
fn a_typed_signature_becomes_a_bash_function_that_binds_each_parameter() {
    let source = "function check(host: string, port: number): boolean {\n  echo \"$host\"\n}\n";

    assert_eq!(
        translate(source),
        "function check { local host=\"$1\" port=\"$2\";\n  echo \"$host\"\n}\n"
    );
}

#[test]
fn an_untyped_bash_function_with_the_function_keyword_stays_the_same() {
    let source = "function check() {\n  true\n}\n";

    assert_eq!(translate(source), source);
}

#[test]
fn a_parameter_with_a_default_binds_the_default_when_the_argument_is_missing() {
    let source = "function check(host: string, port: number = 80): boolean {\n";

    assert_eq!(
        translate(source),
        "function check { local host=\"$1\" port=\"${2-80}\";\n"
    );
}
