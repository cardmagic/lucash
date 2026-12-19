use crate::{TypedFunction, translate, typed_functions};

#[test]
fn a_typed_signature_without_parameters_binds_nothing() {
    let source = "function cleanup(): boolean {\n  echo cleanup\n}\n";

    assert_eq!(translate(source), "function cleanup {\n  echo cleanup\n}\n");
}

#[test]
fn a_one_line_typed_signature_without_parameters_keeps_its_body() {
    let source = "function cleanup(): boolean { echo cleanup; }\n";

    assert_eq!(translate(source), "function cleanup { echo cleanup; }\n");
}

#[test]
fn a_typed_function_name_can_have_a_hyphen() {
    let source = "function deploy-web(host: string) {\n";

    assert_eq!(
        translate(source),
        "function deploy-web { local host=\"$1\";\n"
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
        "function run { local first=\"$1\" others=(\"${@:2}\");\n"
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
            },
            TypedFunction {
                name: String::from("run"),
                parameter_types: vec![String::from("string[]")],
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
        "function check { local level=\"$1\"; __lucash_parameters 'level:number'; __lucash_check_argument check 1 number \"$level\" \"${BASH_SOURCE[1]:-$0}\" \"${BASH_LINENO[0]}\" || return 2;\n"
    );
}

#[test]
fn each_parameter_that_is_not_a_string_gets_its_type_after_the_bindings() {
    let source =
        "function scale(replicas: number, verbose: boolean, host: string, ...rest: string[]) {\n";

    assert_eq!(
        translate(source),
        "function scale { local replicas=\"$1\" verbose=\"$2\" host=\"$3\" rest=(\"${@:4}\"); \
         __lucash_parameters 'replicas:number' 'verbose:boolean'; \
         __lucash_check_argument scale 1 number \"$replicas\" \"${BASH_SOURCE[1]:-$0}\" \"${BASH_LINENO[0]}\" || return 2;\n"
    );
}
