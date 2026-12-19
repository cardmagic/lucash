use crate::check;

const UNTYPED_FUNCTION: &str = "check() {\n  echo \"checked $1\"\n}\n";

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
fn a_directive_on_line_1_makes_the_file_strict() {
    assert_eq!(
        messages(&format!("# typed: strict\n{UNTYPED_FUNCTION}")),
        ["deploy.lsh:2:1: error: function `check` has no typed signature"]
    );
}

#[test]
fn a_directive_on_line_2_after_a_shebang_makes_the_file_strict() {
    assert_eq!(
        messages(&format!(
            "#!/usr/bin/env lucash\n# typed: strict\n{UNTYPED_FUNCTION}"
        )),
        ["deploy.lsh:3:1: error: function `check` has no typed signature"]
    );
}

#[test]
fn a_directive_after_line_2_does_not_make_the_file_strict() {
    assert_eq!(
        messages(&format!(
            "#!/usr/bin/env lucash\necho start\n# typed: strict\n{UNTYPED_FUNCTION}"
        )),
        none()
    );
}

#[test]
fn a_file_without_a_directive_allows_untyped_functions_and_names() {
    assert_eq!(messages(&format!("{UNTYPED_FUNCTION}port=8080\n")), none());
}

#[test]
fn a_strict_function_with_the_function_keyword_is_an_error_at_its_name() {
    assert_eq!(
        messages("# typed: strict\nfunction check {\n  echo checked\n}\n"),
        ["deploy.lsh:2:10: error: function `check` has no typed signature"]
    );
}

#[test]
fn a_strict_function_with_a_typed_signature_is_allowed() {
    assert_eq!(
        messages("# typed: strict\nfunction check(host: string) {\n  echo \"$host\"\n}\n"),
        none()
    );
}

#[test]
fn a_strict_assignment_to_a_new_name_is_an_error_at_its_first_assignment() {
    assert_eq!(
        messages("# typed: strict\nhosts=(web1 web2)\nport=8080\nport=8081\n"),
        [
            "deploy.lsh:2:1: error: `hosts` has no declared type; declare it with var or const",
            "deploy.lsh:3:1: error: `port` has no declared type; declare it with var or const",
        ]
    );
}

#[test]
fn a_strict_assignment_to_a_var_is_allowed() {
    assert_eq!(
        messages("# typed: strict\nvar count: number = 0\ncount=1\n"),
        none()
    );
}

#[test]
fn a_strict_assignment_to_a_shell_variable_is_allowed() {
    assert_eq!(
        messages("# typed: strict\nPATH=\"$HOME/bin:$PATH\"\nIFS=,\n"),
        none()
    );
}

#[test]
fn a_strict_assignment_in_front_of_a_command_is_allowed() {
    assert_eq!(messages("# typed: strict\nLANG=C sort names.txt\n"), none());
}

#[test]
fn a_strict_for_in_loop_variable_is_allowed() {
    assert_eq!(
        messages("# typed: strict\nfor host in web1 web2; do\n  echo \"$host\"\ndone\n"),
        none()
    );
}

#[test]
fn the_typed_readme_example_is_strict_without_errors() {
    let source = crate::tests::STEP_3.replacen(
        "#!/usr/bin/env lucash\n",
        "#!/usr/bin/env lucash\n# typed: strict\n",
        1,
    );

    assert_eq!(messages(&source), none());
}

#[test]
fn a_strict_exported_function_with_a_typed_signature_is_allowed() {
    assert_eq!(
        messages(
            "# typed: strict\nexport function greet(name: string) {\n  echo \"hello $name\"\n}\n"
        ),
        none()
    );
}

#[test]
fn a_strict_assignment_to_a_readline_variable_is_allowed() {
    assert_eq!(
        messages("# typed: strict\nREADLINE_LINE=ls\nREADLINE_POINT=2\nREADLINE_MARK=0\n"),
        none()
    );
}

#[test]
fn a_strict_function_without_parameters_and_with_a_return_type_is_allowed() {
    assert_eq!(
        messages("# typed: strict\nfunction cleanup(): boolean {\n  echo cleanup\n}\ncleanup\n"),
        none()
    );
}

#[test]
fn a_strict_function_with_a_hyphen_in_its_name_is_allowed() {
    assert_eq!(
        messages("# typed: strict\nfunction deploy-web(host: string) {\n  echo \"$host\"\n}\n"),
        none()
    );
}

#[test]
fn a_strict_function_with_a_rest_parameter_is_allowed() {
    assert_eq!(
        messages(
            "# typed: strict\nfunction run_all(...arguments: string[]) {\n  echo \"${arguments[@]}\"\n}\nrun_all a b\n"
        ),
        none()
    );
}

#[test]
fn the_body_function_of_a_function_with_an_ensures_clause_is_not_untyped() {
    let source = "# typed: strict\nfunction probe(host: string): boolean\n  ensures status == 0\n{\n  echo \"probe $host\"\n}\n";

    assert_eq!(messages(source), none());
}
