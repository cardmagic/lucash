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

const DEPLOY: &str = "function deploy(verbose: boolean) {\n  echo \"$verbose\"\n}\n";

#[test]
fn an_arithmetic_expansion_or_a_count_is_a_number() {
    let source = format!("{DEPLOY}deploy $(( 1 + 2 ))\ndeploy \"$#\"\n");

    assert_eq!(
        messages(&source),
        [
            "deploy.lsh:4:8: error: argument 1 of `deploy` must be a boolean, but `$(( 1 + 2 ))` is a number",
            "deploy.lsh:5:8: error: argument 1 of `deploy` must be a boolean, but `\"$#\"` is a number"
        ]
    );
}

#[test]
fn a_number_converts_to_a_number_a_string_or_a_union_with_them() {
    let source = "function wait_for(seconds: number, label: string, size: \"small\" | number) {\n  echo hi\n}\nwait_for $(( 2 * 3 )) $# ${#label}\n";

    assert_eq!(messages(source), none());
}

#[test]
fn a_command_substitution_is_a_string_that_converts_at_runtime() {
    let source = format!("{DEPLOY}deploy \"$(cat flag)\"\n");

    assert_eq!(messages(&source), none());
}

#[test]
fn a_typed_name_has_its_declared_type() {
    let source = format!(
        "{DEPLOY}declare count: number = 3\ndeclare label: string = x\ndeploy \"$count\"\ndeploy \"$label\"\n"
    );

    assert_eq!(
        messages(&source),
        [
            "deploy.lsh:6:8: error: argument 1 of `deploy` must be a boolean, but `\"$count\"` is a number"
        ]
    );
}

#[test]
fn a_name_of_a_union_type_must_convert_in_each_member() {
    let source = "function stop(host: \"db1\") {\n  echo \"$host\"\n}\ndeclare target: \"web1\" | \"db1\" = db1\nstop \"$target\"\n";

    assert_eq!(
        messages(source),
        [
            "deploy.lsh:5:6: error: argument 1 of `stop` must be \"db1\", but `\"$target\"` is \"web1\" | \"db1\""
        ]
    );
}

#[test]
fn a_declare_i_name_is_a_number_and_a_readonly_name_has_its_literal_type() {
    let source = format!(
        "{DEPLOY}declare -i total=4\nreadonly mode=fast\ndeploy $total\ndeploy \"$mode\"\n"
    );

    assert_eq!(
        messages(&source),
        [
            "deploy.lsh:6:8: error: argument 1 of `deploy` must be a boolean, but `$total` is a number",
            "deploy.lsh:7:8: error: argument 1 of `deploy` must be a boolean, but `\"$mode\"` is \"fast\""
        ]
    );
}

#[test]
fn a_name_with_two_different_declarations_has_no_known_type() {
    let source =
        format!("{DEPLOY}declare -i count=1\nshow() {{\n  local count=x\n}}\ndeploy \"$count\"\n");

    assert_eq!(messages(&source), none());
}

#[test]
fn a_typed_parameter_has_its_type_in_the_body() {
    let source = format!("{DEPLOY}function retry(times: number) {{\n  deploy \"$times\"\n}}\n");

    assert_eq!(
        messages(&source),
        [
            "deploy.lsh:5:10: error: argument 1 of `deploy` must be a boolean, but `\"$times\"` is a number"
        ]
    );
}

#[test]
fn the_output_of_a_typed_function_has_its_return_type() {
    let source = format!(
        "{DEPLOY}function size_of(host: string): number {{\n  echo 3\n}}\ndeploy \"$(size_of web1)\"\n"
    );

    assert_eq!(
        messages(&source),
        [
            "deploy.lsh:7:8: error: argument 1 of `deploy` must be a boolean, but `\"$(size_of web1)\"` is a number"
        ]
    );
}

#[test]
fn the_value_of_a_typed_declaration_is_checked_with_its_inferred_type() {
    let source =
        "declare ready: boolean = $(( 1 + 1 ))\ndeclare count: number = $#\nready=\"$count\"\n";

    assert_eq!(
        messages(source),
        [
            "deploy.lsh:1:1: error: `ready` must be a boolean, but `$(( 1 + 1 ))` is a number",
            "deploy.lsh:3:1: error: `ready` must be a boolean, but `\"$count\"` is a number"
        ]
    );
}

#[test]
fn integer_sources_cannot_assume_a_literal_value() {
    let source = r#"function need(count: 3) {
  echo "$count"
}
function caller(n: integer) {
  need "$n"
}
"#;
    assert_eq!(
        messages(source),
        ["deploy.lsh:5:8: error: argument 1 of `need` must be 3, but `\"$n\"` is an integer"]
    );
    assert_eq!(messages(&source.replace("n: integer", "n: 3")), none());
}
