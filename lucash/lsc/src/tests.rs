use crate::check;

const STEP_1: &str = "check() {\n  curl -sf \"http://$1:$2/health\" > /dev/null\n}\n\ncheck web1 8080 || echo \"web1 is down\" >&2\n";

const STEP_2: &str = "function check(host: string, port: number = 80): boolean {\n  curl -sf \"http://$host:$port/health\" > /dev/null\n}\n\ncheck web1 8080 || echo \"web1 is down\" >&2\ncheck web1 http\n";

pub const STEP_3: &str = "#!/usr/bin/env lucash\nconst hosts: string[] = [\"web1\", \"web2\", \"db1\"]\nvar ports: Record<string, number> = { web1: 8080, web2: 8081, db1: 5432 }\n\nfunction check(host: string, port: number = 80): boolean {\n  curl -sf \"http://$host:$port/health\" > /dev/null\n}\n\nfor (const host of hosts) {\n  if ! check \"$host\" \"${ports[$host]}\"; then\n    echo \"$host is down\" >&2\n  fi\n}\n\nconst web = hosts.filter(h => h.startsWith(\"web\"))\nweb.each { |h| ./deploy.sh \"$h\" }\n";

fn messages(file: &str, source: &str) -> Vec<String> {
    check(file, source)
        .iter()
        .map(ToString::to_string)
        .collect()
}

#[test]
fn a_literal_that_is_not_a_number_for_a_number_parameter_is_an_error_at_its_word() {
    assert_eq!(
        messages("check-hosts", STEP_2),
        [
            "check-hosts:6:12: error: argument 2 of `check` must be a number, but \"http\" is not a number"
        ]
    );
}

#[test]
fn empty_text_is_allowed_only_for_a_parameter_with_a_default_value_or_a_question_mark() {
    let source = "function check(host: string, port: number = 80, verbose?: boolean, count: number): boolean {\n  true\n}\ncheck web1 \"\" '' 1\ncheck web1 80 true \"\"\n";

    assert_eq!(
        messages("check-hosts", source),
        [
            "check-hosts:5:20: error: argument 4 of `check` must be a number, but \"\" is not a number"
        ]
    );
}

#[test]
fn a_plain_bash_script_has_no_type_errors() {
    assert_eq!(messages("check-hosts", STEP_1), Vec::<String>::new());
}

#[test]
fn the_typed_readme_example_has_no_type_errors() {
    assert_eq!(messages("check-hosts", STEP_3), Vec::<String>::new());
}

#[test]
fn a_call_inside_a_block_is_checked() {
    let source = "function wait_for(seconds: number) {\n  sleep \"$seconds\"\n}\nif true; then\n  wait_for soon\nfi\n";

    assert_eq!(
        messages("wait", source),
        [
            "wait:5:12: error: argument 1 of `wait_for` must be a number, but \"soon\" is not a number"
        ]
    );
}

#[test]
fn a_quoted_literal_is_checked_without_its_quotes() {
    let source =
        "function wait_for(seconds: number) {\n  sleep \"$seconds\"\n}\nwait_for \"soon\"\n";

    assert_eq!(
        messages("wait", source),
        [
            "wait:4:10: error: argument 1 of `wait_for` must be a number, but \"soon\" is not a number"
        ]
    );
}

#[test]
fn an_argument_with_an_expansion_is_not_checked_before_the_run() {
    let source =
        "function wait_for(seconds: number) {\n  sleep \"$seconds\"\n}\nwait_for \"$delay\"\n";

    assert_eq!(messages("wait", source), Vec::<String>::new());
}

#[test]
fn a_syntax_error_is_reported_as_an_error() {
    assert_eq!(messages("broken", "if true; then\n").len(), 1);
}

#[test]
fn a_call_is_checked_inside_each_kind_of_block() {
    let source = "function wait_for(seconds: number) {\n  sleep \"$seconds\"\n}\n\
        while false; do wait_for a; done\n\
        until true; do wait_for b; done\n\
        case x in x) wait_for c ;; esac\n\
        ( wait_for d )\n\
        { wait_for e; }\n\
        for (( i = 0; i < 1; i++ )); do wait_for f; done\n\
        if false; then :; elif wait_for g; then :; else wait_for h; fi\n\
        helper() { wait_for i; }\n";

    assert_eq!(messages("blocks", source).len(), 9);
}
