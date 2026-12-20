use crate::check;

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
fn a_typed_number_local_needs_no_quotes_in_a_strong_file() {
    let source = "# typed: strong\ndeclare count: number = 3\nseq $count\n";

    assert_eq!(messages(source), none());
}

#[test]
fn a_literal_value_of_the_wrong_type_is_an_error_at_the_declaration() {
    assert_eq!(
        messages("  declare count: number = many\n"),
        ["deploy.lsh:1:3: error: `count` must be a number, but \"many\" is not a number"]
    );
}

#[test]
fn a_later_literal_assignment_of_the_wrong_type_is_an_error() {
    assert_eq!(
        messages("declare count: number = 1\ncount=2\ncount=many\n"),
        ["deploy.lsh:3:1: error: `count` must be a number, but \"many\" is not a number"]
    );
}

#[test]
fn a_boolean_value_must_be_true_or_false() {
    assert_eq!(
        messages("declare ready: boolean = yes\n"),
        ["deploy.lsh:1:1: error: `ready` must be a boolean, but \"yes\" is not a boolean"]
    );
}

#[test]
fn a_value_with_an_expansion_is_not_checked_before_the_run() {
    assert_eq!(
        messages("declare count: number = $(wc -l < hosts)\ncount=\"$1\"\n"),
        none()
    );
}

#[test]
fn an_untyped_declaration_is_an_error_in_a_strict_file() {
    assert_eq!(
        messages("# typed: strict\ndeclare name=web1\n"),
        [
            "deploy.lsh:2:9: error: `name` has no declared type; add one, as in `declare name: string`"
        ]
    );
}

#[test]
fn a_typed_or_inferred_declaration_is_allowed_in_a_strict_file() {
    let source = "# typed: strict\ndeclare name: string = web1\ndeclare -i count=1\ndeclare -a hosts\ndeclare -A ports\nreadonly limit=10\nexport EDITOR=vim\ndeclare IFS=:\n";

    assert_eq!(messages(source), none());
}

#[test]
fn a_command_substitution_of_a_function_with_another_return_type_is_an_error() {
    let source = "function name_of(id: number): string {\n  echo web1\n}\ndeclare port: number = $(name_of 1)\n";

    assert_eq!(
        messages(source),
        ["deploy.lsh:4:1: error: `port` must be a number, but `name_of` returns a string"]
    );
}

#[test]
fn a_command_substitution_of_a_function_with_the_same_return_type_or_into_a_string_is_allowed() {
    let source = "function port_of(service: string): number {\n  echo 443\n}\ndeclare port: number = \"$(port_of https)\"\ndeclare label: string = $(port_of https)\n";

    assert_eq!(messages(source), none());
}

#[test]
fn a_const_or_var_value_that_lsc_cannot_read_is_an_error() {
    assert_eq!(
        messages("var label: string = \"web1\nconst ok = \"$(printf \"\")\"\n"),
        ["deploy.lsh:1:1: error: cannot read the value of `label`: the expression ends too early"]
    );
}

#[test]
fn a_const_value_with_a_command_substitution_and_quotes_is_allowed() {
    assert_eq!(
        messages("var x: string = \"$(printf \"\")\"\nconst y = \"a-$(echo \"b c\")\"\n"),
        none()
    );
}

#[test]
fn a_later_literal_assignment_to_a_typed_var_of_the_wrong_type_is_an_error() {
    assert_eq!(
        messages("var retries: number = 3\nretries=5\nretries=many\n"),
        ["deploy.lsh:3:1: error: `retries` must be a number, but \"many\" is not a number"]
    );
}

#[test]
fn a_later_assignment_to_an_untyped_var_gets_no_check() {
    assert_eq!(messages("var retries = 3\nretries=many\n"), none());
}

#[test]
fn a_number_with_space_around_it_is_a_number() {
    assert_eq!(messages("declare count: number = '  42 '\n"), none());
}

#[test]
fn an_element_assignment_gets_the_check_of_the_element_type() {
    assert_eq!(
        messages(
            "var flags: string[] = []\nflags[0]=true\nvar counts: number[] = []\ncounts[1]=many\nvar ports: Record<string, number> = {}\nports[web]=8080\nports[db]=none\n"
        ),
        [
            "deploy.lsh:4:1: error: `counts` must be a number, but \"many\" is not a number",
            "deploy.lsh:7:1: error: `ports` must be a number, but \"none\" is not a number",
        ]
    );
}
