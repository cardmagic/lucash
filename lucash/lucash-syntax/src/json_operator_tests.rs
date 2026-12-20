use crate::translate;

#[test]
fn the_j_operator_becomes_a_call_of_the_json_builtin() {
    assert_eq!(
        translate("echo \"${event@J}\"\n"),
        "echo \"$(__lucash_json event)\"\n"
    );
}

#[test]
fn each_j_operator_on_a_line_becomes_a_call() {
    assert_eq!(
        translate("printf '%s %s\\n' \"${a@J}\" ${b@J}\n"),
        "printf '%s %s\\n' \"$(__lucash_json a)\" $(__lucash_json b)\n"
    );
}

#[test]
fn a_j_operator_in_single_quotes_stays_text() {
    assert_eq!(translate("echo '${port@J}'\n"), "echo '${port@J}'\n");
}

#[test]
fn a_single_quote_in_double_quotes_does_not_start_a_quote() {
    assert_eq!(
        translate("echo \"it's ${port@J}\"\n"),
        "echo \"it's $(__lucash_json port)\"\n"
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
fn a_j_operator_in_the_head_of_a_block_call_becomes_a_call() {
    let source = "import { around } from \"./lib.lsh\"\naround \"${x@J}\" do\n  echo\ndone\n";

    assert!(
        translate(source).contains("{ around \"$(__lucash_json x)\" __lucash_block_1; }"),
        "{}",
        translate(source)
    );
}
