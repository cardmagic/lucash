use crate::{
    TypedFunction,
    contract::{Clause, ClauseKind, Opening, contracts},
    translate, typed_functions,
};

const HEAD: &str = "function deploy(host: string, replicas: number): boolean\n";

const HEAD_BASH: &str = "__lucash_signature_define deploy host 'string' required '' replicas 'number' required ''; function deploy { __lucash_local host=\"$1\" replicas=\"$2\"; __lucash_check_argument deploy 2 replicas 'number' \"${BASH_SOURCE[1]:-$0}\" \"${BASH_LINENO[0]}\" || return 2;\n";

const BODY: &str = "  ./restart-app \"$host\" \"$replicas\"\n}\n";

const PARAMETERS: &str = "'host:string' 'replicas:number'";

fn require(line: usize, clause: &str) -> String {
    format!(
        "  __lucash_require deploy {line} '{clause}' \"${{BASH_SOURCE[0]:-$0}}\" \"${{BASH_SOURCE[1]:-$0}}\" \"${{BASH_LINENO[0]}}\" {PARAMETERS} || return 2\n"
    )
}

#[test]
fn each_requires_clause_becomes_a_check_on_its_own_line() {
    let source = format!(
        "{HEAD}  requires host != \"\"\n  requires replicas >= 1 && replicas <= 20\n{{\n{BODY}"
    );

    assert_eq!(
        translate(&source),
        format!(
            "{HEAD_BASH}{}{}\n{BODY}",
            require(2, "host != \"\""),
            require(3, "replicas >= 1 && replicas <= 20")
        )
    );
}

#[test]
fn an_ensures_clause_runs_the_body_in_a_second_function_and_checks_after_it() {
    let source = format!("{HEAD}  ensures result || status == 3\n{{\n{BODY}");

    assert_eq!(
        translate(&source),
        format!(
            "{HEAD_BASH}\nfunction __lucash_body_deploy {{ __lucash_local host=\"$1\" replicas=\"$2\"; __lucash_check_argument deploy 2 replicas 'number' \"${{BASH_SOURCE[1]:-$0}}\" \"${{BASH_LINENO[0]}}\" || return 2;\n  ./restart-app \"$host\" \"$replicas\"\n}}; __lucash_run_body __lucash_body_deploy \"$@\"; __lucash_ensure deploy 'boolean' \"${{BASH_SOURCE[0]:-$0}}\" {PARAMETERS} -- 2 'result || status == 3'; }}\n"
        )
    );
}

#[test]
fn a_brace_in_quotes_in_the_body_does_not_end_the_body() {
    let source = format!("{HEAD}  ensures status == 0\n{{\n  echo '}}'\n}}\n");

    assert!(
        translate(&source).ends_with("  echo '}'\n}; __lucash_run_body __lucash_body_deploy \"$@\"; __lucash_ensure deploy 'boolean' \"${BASH_SOURCE[0]:-$0}\" 'host:string' 'replicas:number' -- 2 'status == 0'; }\n")
    );
}

#[test]
fn blank_and_comment_lines_can_come_between_the_signature_and_the_brace() {
    let source =
        format!("{HEAD}\n  # the caller checks the host\n  requires host != \"\"\n{{\n{BODY}");

    assert_eq!(
        translate(&source),
        format!(
            "{HEAD_BASH}\n  # the caller checks the host\n{}\n{BODY}",
            require(4, "host != \"\"")
        )
    );
}

#[test]
fn a_signature_with_the_brace_on_the_next_line_and_no_clauses_is_a_typed_function() {
    let source = format!("{HEAD}{{\n{BODY}");

    assert_eq!(translate(&source), format!("{HEAD_BASH}\n{BODY}"));
}

#[test]
fn a_signature_at_the_end_of_the_text_translates_with_its_clauses() {
    let source = format!("{HEAD}  requires host != \"\"\n");

    assert_eq!(
        translate(&source),
        format!("{HEAD_BASH}{}", require(2, "host != \"\""))
    );
}

#[test]
fn a_signature_followed_by_another_line_stays_bash() {
    let source = format!("{HEAD}  requires host != \"\"\necho next\n");

    assert_eq!(translate(&source), source);
}

#[test]
fn a_function_without_parameters_or_return_type_with_the_brace_on_the_next_line_stays_bash() {
    let source = "function cleanup()\n{\n  rm -rf ./tmp\n}\n";

    assert_eq!(translate(source), source);
}

#[test]
fn an_exported_signature_with_a_contract_exports_the_function() {
    let source = format!("export {HEAD}  requires host != \"\"\n{{\n{BODY}");

    assert_eq!(
        translate(&source),
        format!(
            "__lucash_export deploy; {HEAD_BASH}{}\n{BODY}",
            require(2, "host != \"\"")
        )
    );
}

#[test]
fn a_clause_text_with_a_single_quote_stays_one_bash_word() {
    let source = "function greet(name: string)\n  requires name != \"it's\"\n{\n}\n";

    assert!(translate(source).contains("__lucash_require greet 2 'name != \"it'\\''s\"'"));
}

#[test]
fn typed_functions_lists_a_function_with_a_contract() {
    let source = format!("{HEAD}  requires host != \"\"\n{{\n{BODY}");

    assert_eq!(
        typed_functions(&source),
        vec![TypedFunction {
            name: String::from("deploy"),
            parameter_types: vec![String::from("string"), String::from("number")],
            takes_empty: vec![false, false],
        }]
    );
}

#[test]
fn contracts_gives_each_clause_with_its_line_and_column() {
    let source = format!("{HEAD}  requires host != \"\"\n    ensures status == 0\n{{\n{BODY}");
    let found = contracts(&source);
    assert_eq!(found.len(), 1);
    let contract = found.first().unwrap();

    assert_eq!(contract.name, "deploy");
    assert_eq!(contract.line, 1);
    assert_eq!(contract.return_type, "boolean");
    assert_eq!(contract.opening, Opening::Line(4));
    assert_eq!(
        contract.clauses,
        vec![
            Clause {
                kind: ClauseKind::Requires,
                expression: String::from("host != \"\""),
                line: 2,
                column: 12,
            },
            Clause {
                kind: ClauseKind::Ensures,
                expression: String::from("status == 0"),
                line: 3,
                column: 13,
            },
        ]
    );
    let parameters: Vec<(&str, &str)> = contract
        .parameters
        .iter()
        .map(|parameter| (parameter.name.as_str(), parameter.type_name.as_str()))
        .collect();
    assert_eq!(parameters, vec![("host", "string"), ("replicas", "number")]);
}

#[test]
fn contracts_marks_a_signature_without_its_brace() {
    let source = format!("{HEAD}  requires host != \"\"\necho next\n");
    let found = contracts(&source);

    assert_eq!(
        found
            .iter()
            .map(|contract| &contract.opening)
            .collect::<Vec<_>>(),
        vec![&Opening::Missing(3)]
    );
}

#[test]
fn an_ensures_clause_with_result_of_a_value_return_type_captures_the_output() {
    let source =
        "function port_of(service: string): number\n  ensures result > 0\n{\n  echo 443\n}\n";

    assert!(translate(source).ends_with(
        "}; __lucash_run_body --capture __lucash_body_port_of \"$@\"; __lucash_ensure port_of 'number' \"${BASH_SOURCE[0]:-$0}\" 'service:string' -- 2 'result > 0'; }\n"
    ));
}

#[test]
fn an_ensures_clause_without_result_does_not_capture_the_output() {
    let source =
        "function port_of(service: string): number\n  ensures status == 0\n{\n  echo 443\n}\n";

    assert!(
        translate(source)
            .contains("}; __lucash_run_body __lucash_body_port_of \"$@\"; __lucash_ensure")
    );
}

#[test]
fn return_types_lists_the_return_type_of_each_typed_function() {
    let source = "function port_of(service: string): number {\n}\nfunction check(host: string)\n{\n}\nfunction is_up(host: string): boolean\n  ensures status == 0\n{\n}\n";

    assert_eq!(
        crate::return_types(source),
        vec![
            (String::from("port_of"), String::from("number")),
            (String::from("check"), String::new()),
            (String::from("is_up"), String::from("boolean")),
        ]
    );
}
