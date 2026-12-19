use crate::check;

const HEAD: &str = "function deploy(host: string, replicas: number): boolean\n";

fn messages(source: &str) -> Vec<String> {
    check("deploy.lsh", source)
        .iter()
        .map(ToString::to_string)
        .collect()
}

fn with_clauses(clauses: &str) -> String {
    format!("{HEAD}{clauses}{{\n  echo \"$host\"\n}}\n")
}

#[test]
fn clauses_that_use_parameters_status_and_result_have_no_errors() {
    let source =
        with_clauses("  requires host != \"\" && replicas > 0\n  ensures result || status == 3\n");

    assert_eq!(messages(&source), Vec::<String>::new());
}

#[test]
fn a_clause_that_cannot_be_read_is_an_error_at_its_expression() {
    assert_eq!(
        messages(&with_clauses("  requires replicas >\n")),
        ["deploy.lsh:2:12: error: cannot read the clause: the expression ends too early"]
    );
}

#[test]
fn a_name_that_is_not_a_parameter_is_an_error() {
    assert_eq!(
        messages(&with_clauses("  requires limit > 0\n")),
        ["deploy.lsh:2:12: error: `limit` is not a parameter of `deploy`"]
    );
    assert_eq!(
        messages(&with_clauses("  requires host != \"$limit\"\n")),
        ["deploy.lsh:2:12: error: `limit` is not a parameter of `deploy`"]
    );
}

#[test]
fn the_parameter_of_an_arrow_function_is_a_known_name() {
    let source = "function check(hosts: string[]): boolean\n  requires [hosts].filter(h => h != \"\") != [\"x\"]\n{\n}\n";

    assert_eq!(messages(source), Vec::<String>::new());
}

#[test]
fn result_without_the_return_type_boolean_is_an_error() {
    let source =
        "function count(limit: number): number\n  ensures result\n{\n  echo \"$limit\"\n}\n";

    assert_eq!(
        messages(source),
        ["deploy.lsh:2:11: error: `result` needs the return type boolean"]
    );
}

#[test]
fn status_and_result_in_a_requires_clause_are_errors() {
    assert_eq!(
        messages(&with_clauses("  requires status == 0\n  requires result\n")),
        [
            "deploy.lsh:2:12: error: a `requires` clause cannot use `status`: the body has not run",
            "deploy.lsh:3:12: error: a `requires` clause cannot use `result`: the body has not run",
        ]
    );
}

#[test]
fn a_parameter_named_status_in_a_function_with_an_ensures_clause_is_an_error() {
    let source = "function wait_for(status: string): boolean\n  ensures status == 0\n{\n}\n";

    assert_eq!(
        messages(source),
        [
            "deploy.lsh:1:19: error: a function with an `ensures` clause cannot have a parameter named `status`"
        ]
    );
}

#[test]
fn a_signature_without_its_brace_is_an_error_at_the_next_line() {
    let source = format!("{HEAD}  requires host != \"\"\n  echo next\n");

    assert_eq!(
        messages(&source),
        [
            "deploy.lsh:3:3: error: expected `requires`, `ensures`, or `{` after the signature of `deploy`"
        ]
    );
}

#[test]
fn a_file_at_the_level_off_gets_no_clause_errors() {
    let source = format!("# typed: off\n{}", with_clauses("  requires limit > 0\n"));

    assert_eq!(messages(&source), Vec::<String>::new());
}

#[test]
fn an_expect_error_comment_above_a_clause_allows_its_error() {
    let source =
        with_clauses("  # lsc-expect-error: limit comes from the caller\n  requires limit > 0\n");

    assert_eq!(messages(&source), Vec::<String>::new());
}
