use crate::translate;

#[test]
fn the_j_operator_stays_for_the_parser_of_the_bash_engine() {
    assert_eq!(translate("echo \"${event@J}\"\n"), "echo \"${event@J}\"\n");
}

#[test]
fn each_j_operator_on_a_line_stays_for_the_parser() {
    assert_eq!(
        translate("printf '%s %s\\n' \"${a@J}\" ${b@J}\n"),
        "printf '%s %s\\n' \"${a@J}\" ${b@J}\n"
    );
}

#[test]
fn a_j_operator_in_single_quotes_stays_text() {
    assert_eq!(translate("echo '${port@J}'\n"), "echo '${port@J}'\n");
}

#[test]
fn a_single_quote_in_double_quotes_keeps_the_j_operator() {
    assert_eq!(
        translate("echo \"it's ${port@J}\"\n"),
        "echo \"it's ${port@J}\"\n"
    );
}

#[test]
fn an_escaped_dollar_stays_text() {
    assert_eq!(translate("echo \\${port@J}\n"), "echo \\${port@J}\n");
}

#[test]
fn other_transforms_stay_bash() {
    assert_eq!(translate("echo \"${port@Q}\"\n"), "echo \"${port@Q}\"\n");
}

#[test]
fn a_j_operator_in_the_head_of_a_block_call_goes_into_the_call() {
    let source = "import { around } from \"./lib.lsh\"\naround \"${x@J}\" do\n  echo\ndone\n";

    assert!(
        translate(source).contains("{ around \"${x@J}\" __lucash_block_1; }"),
        "{}",
        translate(source)
    );
}
