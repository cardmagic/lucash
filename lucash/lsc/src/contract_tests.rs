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
fn result_without_a_return_type_is_an_error() {
    let source = "function count(limit: number)\n  ensures result\n{\n  echo \"$limit\"\n}\n";

    assert_eq!(
        messages(source),
        ["deploy.lsh:2:11: error: `result` needs a return type"]
    );
}

#[test]
fn result_of_a_value_return_type_is_allowed() {
    let source = "function count(limit: number): number\n  ensures result <= limit\n{\n  echo \"$limit\"\n}\n";

    assert_eq!(messages(source), Vec::<String>::new());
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

fn with_calls(clauses: &str, calls: &str) -> String {
    format!("{}{calls}", with_clauses(clauses))
}

#[test]
fn a_literal_call_that_breaks_a_requires_clause_is_an_error_at_the_call() {
    let source = with_calls(
        "  requires replicas >= 1 && replicas <= 20\n",
        "deploy web1 3\ndeploy web1 0\n",
    );

    assert_eq!(
        messages(&source),
        [
            "deploy.lsh:7:1: error: call of `deploy` breaks `requires replicas >= 1 && replicas <= 20` (line 2)"
        ]
    );
}

#[test]
fn a_call_with_an_expansion_is_not_checked() {
    let source = with_calls("  requires replicas >= 1\n", "deploy web1 \"$count\"\n");

    assert_eq!(messages(&source), Vec::<String>::new());
}

#[test]
fn a_missing_argument_is_empty_text_and_a_default_gives_its_value() {
    let source = "function greet(name?: string, place: string = home): boolean\n  requires name != \"\" && place == \"home\"\n{\n}\ngreet\ngreet ann\ngreet ann work\n";

    assert_eq!(
        messages(source),
        [
            "deploy.lsh:5:1: error: call of `greet` breaks `requires name != \"\" && place == \"home\"` (line 2)",
            "deploy.lsh:7:1: error: call of `greet` breaks `requires name != \"\" && place == \"home\"` (line 2)",
        ]
    );
}

#[test]
fn an_empty_argument_takes_the_default_value() {
    let source = "function greet(name: string, place: string = home): boolean\n  requires place == \"home\"\n{\n}\ngreet ann \"\"\ngreet ann ''\n";

    assert_eq!(messages(source), Vec::<String>::new());
}

#[test]
fn or_stops_at_a_left_side_that_is_true() {
    let source = with_calls(
        "  requires host == \"local\" || replicas > 0\n",
        "deploy local 0\ndeploy web1 0\n",
    );

    assert_eq!(
        messages(&source),
        [
            "deploy.lsh:7:1: error: call of `deploy` breaks `requires host == \"local\" || replicas > 0` (line 2)"
        ]
    );
}

#[test]
fn a_boolean_parameter_folds_true_and_false() {
    let source = "function toggle(on: boolean): boolean\n  requires !(on == false)\n{\n}\ntoggle false\ntoggle true\n";

    assert_eq!(
        messages(source),
        ["deploy.lsh:5:1: error: call of `toggle` breaks `requires !(on == false)` (line 2)"]
    );
}

#[test]
fn a_clause_that_lsc_cannot_fold_is_not_checked_at_a_call() {
    let source = with_calls(
        "  requires [host].filter(h => h != \"\") != [\"x\"]\n  requires replicas > \"x\"\n",
        "deploy db1 3\n",
    );

    assert_eq!(messages(&source), Vec::<String>::new());
}

#[test]
fn a_clause_with_a_rest_parameter_is_not_checked_at_a_call() {
    let source = "function run(...names: string[]): boolean\n  requires names != \"\"\n{\n}\nrun\n";

    assert_eq!(messages(source), Vec::<String>::new());
}

#[test]
fn a_number_argument_that_is_not_a_number_gets_only_the_argument_error() {
    let source = with_calls("  requires replicas >= 1\n", "deploy web1 many\n");

    assert_eq!(
        messages(&source),
        [
            "deploy.lsh:6:13: error: argument 2 of `deploy` must be a number, but \"many\" is not a number"
        ]
    );
}

#[test]
fn an_expect_error_comment_above_a_call_allows_a_broken_requires_clause() {
    let source = with_calls(
        "  requires replicas >= 1\n",
        "# lsc-expect-error: the test calls it with 0 on purpose\ndeploy web1 0\n",
    );

    assert_eq!(messages(&source), Vec::<String>::new());
}

#[test]
fn a_literal_call_that_breaks_a_clause_with_a_method_is_an_error() {
    let source = "function path_prepend(dir: string)\n  requires dir.startsWith(\"/\")\n{\n  echo \"$dir\"\n}\npath_prepend /usr/local/bin\npath_prepend relative/bin\n";

    assert_eq!(
        messages(source),
        [
            "deploy.lsh:7:1: error: call of `path_prepend` breaks `requires dir.startsWith(\"/\")` (line 2)"
        ]
    );
}

#[test]
fn a_literal_call_that_breaks_a_clause_with_a_string_of_a_parameter_is_an_error() {
    let source = "function greet(name: string)\n  requires \"${name}!\" != \"!\"\n{\n  echo \"$name\"\n}\ngreet ann\ngreet \"\"\n";

    assert_eq!(
        messages(source),
        ["deploy.lsh:7:1: error: call of `greet` breaks `requires \"${name}!\" != \"!\"` (line 2)"]
    );
}

#[test]
fn each_parameter_of_an_arrow_function_is_a_known_name() {
    let source = "function check(hosts: string[]): boolean\n  requires [hosts].filter((h, i) => h != \"\" && i >= 0) != [\"x\"]\n{\n}\n";

    assert_eq!(messages(source), Vec::<String>::new());
}

#[test]
fn an_assignment_word_is_an_argument_of_the_fold() {
    let source = with_calls("  requires replicas >= 1\n", "deploy name=web 0\n");

    assert_eq!(
        messages(&source),
        ["deploy.lsh:6:1: error: call of `deploy` breaks `requires replicas >= 1` (line 2)"]
    );
}
