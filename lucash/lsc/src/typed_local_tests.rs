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
