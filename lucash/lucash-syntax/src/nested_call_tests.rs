use crate::translate;

const IMPORT: &str = "import { around } from \"./lib.lsh\"\n";

fn body_of(source: &str) -> String {
    let translated = translate(&format!("{IMPORT}{source}"));
    translated
        .split_once('\n')
        .map(|(_import, rest)| rest.to_owned())
        .unwrap_or_default()
}

const OUTER: &str =
    "function __lucash_block_1_call { around a __lucash_block_1; }; function __lucash_block_1 {";
const INNER: &str =
    "{ function __lucash_block_2_call { around b __lucash_block_2; }; function __lucash_block_2 {";
const OUTER_CALL: &str = "}; __lucash_block_1_call \"$@\"\n";
const INNER_CALL: &str = "}; __lucash_block_2_call \"$@\"; }";

#[test]
fn a_one_line_brace_block_in_a_one_line_brace_block_is_a_block_call() {
    assert_eq!(
        body_of("around a { around b { echo hi } }\n"),
        format!("{OUTER} {INNER} echo hi; {INNER_CALL}; {OUTER_CALL}")
    );
}

#[test]
fn a_one_line_brace_block_in_a_one_line_do_block_is_a_block_call() {
    assert_eq!(
        body_of("around a do around b { echo hi }; done\n"),
        format!("{OUTER} {INNER} echo hi; {INNER_CALL}; {OUTER_CALL}")
    );
}

#[test]
fn a_one_line_do_block_in_a_one_line_brace_block_is_a_block_call_in_one_group() {
    assert_eq!(
        body_of("around a { around b do echo hi; done }\n"),
        format!(
            "{OUTER} {{ function __lucash_block_2_group_call {{ around b __lucash_block_2_group; }}; function __lucash_block_2_group {{ echo hi; }}; __lucash_block_2_group_call \"$@\"; }}; {OUTER_CALL}"
        )
    );
}

#[test]
fn an_inner_block_call_after_an_operator_is_one_group() {
    assert_eq!(
        body_of("around a { false && around b { echo hi } }\n"),
        format!("{OUTER} false && {INNER} echo hi; {INNER_CALL}; {OUTER_CALL}")
    );
    assert_eq!(
        body_of("around a { around b { echo hi } | cat }\n"),
        format!("{OUTER} {INNER} echo hi; {INNER_CALL} | cat; {OUTER_CALL}")
    );
}

#[test]
fn the_braces_of_a_function_in_an_inner_block_do_not_end_the_block() {
    assert_eq!(
        body_of("around a { around b { function helper { echo hi; }; helper }; echo after }\n"),
        format!(
            "{OUTER} {INNER} function helper {{ echo hi; }}; helper; {INNER_CALL}; echo after; {OUTER_CALL}"
        )
    );
}

#[test]
fn a_command_after_an_inner_block_call_stays_in_the_outer_block() {
    assert_eq!(
        body_of("around a { around b { echo hi }; echo after }\n"),
        format!("{OUTER} {INNER} echo hi; {INNER_CALL}; echo after; {OUTER_CALL}")
    );
}

#[test]
fn blocks_nest_to_each_depth_and_get_their_names_from_the_outside_in() {
    let body = body_of("around a { around b { around c { echo hi } } }\n");

    assert_eq!(
        body,
        format!(
            "{OUTER} {INNER} {{ function __lucash_block_3_call {{ around c __lucash_block_3; }}; function __lucash_block_3 {{ echo hi; }}; __lucash_block_3_call \"$@\"; }}; {INNER_CALL}; {OUTER_CALL}"
        )
    );
}

#[test]
fn an_inner_block_call_in_a_brace_block_over_several_lines_is_a_block_call() {
    assert_eq!(
        body_of("around a { around b { echo hi }\n  echo next\n}\n"),
        format!("{OUTER} {INNER} echo hi; {INNER_CALL}\n  echo next\n{OUTER_CALL}")
    );
}

#[test]
fn a_brace_in_quotes_and_a_name_that_takes_no_block_stay_bash() {
    assert_eq!(
        body_of("around a { echo \"{ }\" }\n"),
        format!("{OUTER} echo \"{{ }}\"; {OUTER_CALL}")
    );
    assert_eq!(
        body_of("around a { other { x; } }\n"),
        format!("{OUTER} other {{ x; }}; {OUTER_CALL}")
    );
}

#[test]
fn a_bash_group_in_an_inner_block_does_not_end_it() {
    assert_eq!(
        body_of("around a { around b { { echo hi; } } }\n"),
        format!("{OUTER} {INNER} {{ echo hi; }}; {INNER_CALL}; {OUTER_CALL}")
    );
}

#[test]
fn an_inner_do_block_call_on_the_first_line_of_a_brace_block_over_several_lines_keeps_the_outer_close()
 {
    assert_eq!(
        body_of("around a { around b do echo hi; done\n  echo next\n}\n"),
        format!(
            "{OUTER} {{ function __lucash_block_2_group_call {{ around b __lucash_block_2_group; }}; function __lucash_block_2_group {{ echo hi; }}; __lucash_block_2_group_call \"$@\"; }}\n  echo next\n{OUTER_CALL}"
        )
    );
}
