use crate::check;

fn messages(source: &str) -> Vec<String> {
    check("deploy.lsh", source)
        .iter()
        .map(ToString::to_string)
        .collect()
}

fn deploy_with(clause: &str, calls: &str) -> String {
    format!(
        "function deploy(host: string, replicas: number): boolean\n  requires {clause}\n{{\n  echo \"$host\"\n}}\n{calls}"
    )
}

#[test]
fn a_clause_with_arithmetic_folds_at_a_literal_call() {
    let source = deploy_with(
        "replicas * 2 + 1 <= 11 && -replicas < 0",
        "deploy web1 5\ndeploy web1 6\ndeploy web1 0\n",
    );

    assert_eq!(
        messages(&source),
        [
            "deploy.lsh:7:1: error: call of `deploy` breaks `requires replicas * 2 + 1 <= 11 && -replicas < 0` (line 2)",
            "deploy.lsh:8:1: error: call of `deploy` breaks `requires replicas * 2 + 1 <= 11 && -replicas < 0` (line 2)",
        ]
    );
}

#[test]
fn a_clause_that_joins_strings_with_plus_folds_at_a_literal_call() {
    let source = deploy_with(
        "host + \".local\" != \"db1.local\"",
        "deploy web1 1\ndeploy db1 1\n",
    );

    assert_eq!(
        messages(&source),
        [
            "deploy.lsh:7:1: error: call of `deploy` breaks `requires host + \".local\" != \"db1.local\"` (line 2)"
        ]
    );
}

#[test]
fn a_clause_with_a_division_by_zero_is_not_checked_at_a_call() {
    let source = deploy_with("10 / replicas > 1", "deploy web1 0\n");

    assert_eq!(messages(&source), Vec::<String>::new());
}

#[test]
fn a_clause_with_coalesce_and_a_conditional_folds_at_a_literal_call() {
    let source = deploy_with(
        "((host == \"db1\" ? replicas : 1) ?? 0) >= 1 && (null ?? replicas) > 0",
        "deploy web1 0\ndeploy db1 1\ndeploy db1 0\n",
    );

    assert_eq!(
        messages(&source),
        [
            "deploy.lsh:6:1: error: call of `deploy` breaks `requires ((host == \"db1\" ? replicas : 1) ?? 0) >= 1 && (null ?? replicas) > 0` (line 2)",
            "deploy.lsh:8:1: error: call of `deploy` breaks `requires ((host == \"db1\" ? replicas : 1) ?? 0) >= 1 && (null ?? replicas) > 0` (line 2)",
        ]
    );
}

#[test]
fn a_clause_with_an_expression_in_a_string_folds_at_a_literal_call() {
    let source = deploy_with(
        "\"${replicas * 2}x\" != '4x'",
        "deploy web1 1\ndeploy web1 2\n",
    );

    assert_eq!(
        messages(&source),
        [
            "deploy.lsh:7:1: error: call of `deploy` breaks `requires \"${replicas * 2}x\" != '4x'` (line 2)"
        ]
    );
}

#[test]
fn a_name_in_an_expression_in_a_string_must_be_a_parameter() {
    let source = deploy_with("\"${limit + 1}\" != \"\"", "");

    assert_eq!(
        messages(&source),
        ["deploy.lsh:2:12: error: `limit` is not a parameter of `deploy`"]
    );
}

#[test]
fn a_clause_with_the_length_of_a_string_folds_at_a_literal_call() {
    let source = deploy_with("host.length >= 3", "deploy web1 1\ndeploy db 1\n");

    assert_eq!(
        messages(&source),
        ["deploy.lsh:7:1: error: call of `deploy` breaks `requires host.length >= 3` (line 2)"]
    );
}

#[test]
fn a_clause_with_an_index_or_question_dot_is_not_checked_at_a_call() {
    let source = deploy_with("host[0] == \"w\" && host?.length > 9", "deploy db1 1\n");

    assert_eq!(messages(&source), Vec::<String>::new());
}

#[test]
fn a_clause_with_a_string_method_folds_at_a_literal_call() {
    let source = deploy_with(
        "host.endsWith(\".lan\") && host.toLowerCase().trim().includes(\"web\")",
        "deploy web1.lan 1\ndeploy WEB2.lan 1\ndeploy db1.lan 1\ndeploy web1 1\n",
    );

    assert_eq!(
        messages(&source),
        [
            "deploy.lsh:8:1: error: call of `deploy` breaks `requires host.endsWith(\".lan\") && host.toLowerCase().trim().includes(\"web\")` (line 2)",
            "deploy.lsh:9:1: error: call of `deploy` breaks `requires host.endsWith(\".lan\") && host.toLowerCase().trim().includes(\"web\")` (line 2)",
        ]
    );
}

#[test]
fn a_call_or_a_command_substitution_in_a_clause_is_an_error() {
    assert_eq!(
        messages(&deploy_with("valid(host)", "")),
        ["deploy.lsh:2:12: error: a call of `valid` can run only in the value of a const or var"]
    );
    assert_eq!(
        messages(&deploy_with("host != \"${\"$(date)\"}\"", "")),
        ["deploy.lsh:2:12: error: `$(date)` can run only in the value of a const or var"]
    );
}

#[test]
fn a_clause_with_typeof_folds_at_a_literal_call() {
    let source = deploy_with(
        "typeof replicas == \"number\" && typeof host != \"string\"",
        "deploy web1 1\n",
    );

    assert_eq!(
        messages(&source),
        [
            "deploy.lsh:6:1: error: call of `deploy` breaks `requires typeof replicas == \"number\" && typeof host != \"string\"` (line 2)"
        ]
    );
    assert_eq!(
        messages(&deploy_with("typeof limit == \"number\"", "")),
        ["deploy.lsh:2:12: error: `limit` is not a parameter of `deploy`"]
    );
}
