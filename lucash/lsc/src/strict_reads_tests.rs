use crate::check;

fn messages(source: &str) -> Vec<String> {
    check("deploy.lsh", source)
        .iter()
        .map(ToString::to_string)
        .collect()
}

fn strict(body: &str) -> Vec<String> {
    messages(&format!("# typed: strict\n{body}"))
}

fn none() -> Vec<String> {
    Vec::new()
}

#[test]
fn a_positional_parameter_in_a_typed_function_is_an_error() {
    assert_eq!(
        strict("function greet(name: string) {\n  echo \"hello $1\"\n}\n"),
        ["deploy.lsh:3:8: error: a typed function uses its parameter names, not `$1`"]
    );
}

#[test]
#[expect(
    clippy::literal_string_with_formatting_args,
    reason = "the text is bash, where `${2:-web1}` is a positional parameter"
)]
fn all_positional_parameters_and_a_default_are_errors() {
    assert_eq!(
        strict("function run(name: string) {\n  ./tool \"$@\" \"${2:-web1}\"\n}\n"),
        [
            "deploy.lsh:3:10: error: a typed function uses its parameter names, not `$@`",
            "deploy.lsh:3:15: error: a typed function uses its parameter names, not `${2:-web1}`",
        ]
    );
}

#[test]
fn the_script_name_and_the_count_of_arguments_are_allowed() {
    assert_eq!(
        strict("function usage(name: string) {\n  echo \"$0 $# $name\"\n}\n"),
        none()
    );
}

#[test]
fn the_generated_code_of_a_contract_is_allowed() {
    let source = "function probe(host: string): boolean\n  requires host != \"\"\n  ensures status == 0\n{\n  echo \"$host\"\n}\n";

    assert_eq!(strict(source), none());
}

#[test]
fn a_positional_parameter_is_allowed_at_the_basic_level() {
    assert_eq!(
        messages("function greet(name: string) {\n  echo \"$1\"\n}\n"),
        none()
    );
}

#[test]
fn an_untyped_environment_variable_is_an_error_where_the_file_reads_it_first() {
    assert_eq!(
        strict("echo \"$API_TOKEN\"\necho \"$API_TOKEN\"\n"),
        [
            "deploy.lsh:2:6: error: `API_TOKEN` comes from the environment; give it a type where the file reads it first, as in `const api_token: string = \"$API_TOKEN\"`"
        ]
    );
}

#[test]
fn a_typed_const_or_local_at_the_first_read_gives_the_type() {
    assert_eq!(
        strict("const token: string = \"$API_TOKEN\"\necho \"$API_TOKEN\"\n"),
        none()
    );
    assert_eq!(strict("declare region: string = $REGION\n"), none());
}

#[test]
fn an_untyped_const_at_the_first_read_is_an_error() {
    assert_eq!(
        strict("const token = \"$API_TOKEN\"\n"),
        [
            "deploy.lsh:2:1: error: `API_TOKEN` comes from the environment; give it a type where the file reads it first, as in `const api_token: string = \"$API_TOKEN\"`"
        ]
    );
}

#[test]
fn shell_variables_and_names_that_the_file_declares_are_not_from_the_environment() {
    let source = "var count: number = 1\necho \"$HOME $PATH $count\"\nfor host in web1 web2; do\n  echo \"$host\"\ndone\nread -r line < hosts.txt\necho \"$line\"\nexport REGION=west\necho \"$REGION\"\n";

    assert_eq!(strict(source), none());
}

#[test]
fn variables_that_the_shell_sets_are_not_from_the_environment() {
    let source = "echo \"$LINENO ${BASH_SOURCE[0]} ${BASH_LINENO[0]} ${FUNCNAME[0]}\"\necho \"$BASHPID $BASH_SUBSHELL $EPOCHREALTIME $EPOCHSECONDS $RANDOM $SECONDS\"\necho \"$PPID $UID $EUID $HOSTNAME $OSTYPE $SHLVL ${PIPESTATUS[0]} ${BASH_REMATCH[0]}\"\n";

    assert_eq!(strict(source), none());
}

#[test]
fn a_positional_parameter_in_the_value_of_a_typed_local_is_an_error() {
    assert_eq!(
        strict("function greet(name: string): boolean {\n  local first: string = \"$1\"\n}\n"),
        ["deploy.lsh:3:3: error: a typed function uses its parameter names, not `$1`"]
    );
}

#[test]
fn untyped_positional_reads_are_not_environment_reads() {
    assert_eq!(
        strict(
            r#"const name = "$1"
const script = "$0"
const tenth = "${10}"
"#
        ),
        none()
    );
}

#[test]
fn typed_functions_cannot_read_positional_parameters_inside_const_expressions() {
    let source = r#"function first(name: string) {
  const argument: string = "$1"
  var tenth: number = "${010}"
  const literal: string = '$1'
  const escaped: string = "\$1"
  const script: string = "$0"
}
"#;
    assert_eq!(
        strict(source),
        [
            "deploy.lsh:3:3: error: a typed function uses its parameter names, not `${1}`",
            "deploy.lsh:4:3: error: a typed function uses its parameter names, not `${010}`",
        ]
    );
}
