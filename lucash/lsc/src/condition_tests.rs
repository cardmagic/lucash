use crate::check;

fn messages(source: &str) -> Vec<String> {
    check("deploy.lsh", source)
        .iter()
        .map(ToString::to_string)
        .collect()
}

#[test]
fn conditions_that_parse_have_no_errors() {
    let source = "var count: number = 0\nwhile (count < 3) {\n  count=$((count + 1))\n}\nif (count == 3) { echo done } else { echo no }\n";

    assert_eq!(messages(source), Vec::<String>::new());
}

#[test]
fn a_condition_that_cannot_be_read_is_an_error_at_its_expression() {
    let source = "var count: number = 0\nwhile (count <) {\n  echo\n}\n";

    assert_eq!(
        messages(source),
        ["deploy.lsh:2:8: error: cannot read the condition: the expression ends too early"]
    );
}

#[test]
fn a_condition_of_a_one_line_else_if_is_an_error_at_its_column() {
    let source = "if (ready) { echo a } else if (count >) { echo b }\n";

    assert_eq!(
        messages(source),
        ["deploy.lsh:1:32: error: cannot read the condition: the expression ends too early"]
    );
}

#[test]
fn a_condition_at_the_off_level_has_no_error() {
    let source = "# typed: off\nif (count >) {\n}\n";

    assert_eq!(messages(source), Vec::<String>::new());
}

#[test]
fn an_untyped_environment_variable_in_a_condition_is_an_error_in_a_strict_file() {
    let source = "# typed: strict\nif (DEPLOY_READY) {\n  echo ready\n}\n";

    assert_eq!(
        messages(source),
        [
            "deploy.lsh:2:5: error: `DEPLOY_READY` comes from the environment; give it a type where the file reads it first, as in `const deploy_ready: string = \"$DEPLOY_READY\"`"
        ]
    );
}

#[test]
fn a_name_that_the_file_declares_in_a_condition_is_allowed_in_a_strict_file() {
    let source = "# typed: strict\nvar ready: boolean = true\nwhile (ready) {\n  ready=false\n}\n";

    assert_eq!(messages(source), Vec::<String>::new());
}
