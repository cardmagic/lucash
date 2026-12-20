use crate::translate;

const IMPORT: &str = "import { around } from \"./lib.lsh\"\n";

fn body_of(source: &str) -> String {
    let translated = translate(&format!("{IMPORT}{source}"));
    translated
        .split_once('\n')
        .map(|(_import, rest)| rest.to_owned())
        .unwrap_or_default()
}

#[test]
fn a_do_block_on_an_imported_name_becomes_a_function_that_a_thunk_passes_to_the_call() {
    assert_eq!(
        body_of("around one do\n  echo inside\ndone\n"),
        "function __lucash_block_1_call { around one __lucash_block_1; }; function __lucash_block_1 {\n  echo inside\n}; __lucash_block_1_call \"$@\"\n"
    );
}

#[test]
fn a_one_line_brace_block_on_an_imported_name_defines_and_calls_on_its_line() {
    assert_eq!(
        body_of("around two { echo inside }\n"),
        "function __lucash_block_1_call { around two __lucash_block_1; }; function __lucash_block_1 { echo inside; }; __lucash_block_1_call \"$@\"\n"
    );
}

#[test]
fn a_one_line_do_block_on_an_imported_name_closes_at_its_done() {
    assert_eq!(
        body_of("around three do echo inside; done\n"),
        "function __lucash_block_1_call { around three __lucash_block_1; }; function __lucash_block_1 { echo inside; }; __lucash_block_1_call \"$@\"\n"
    );
}

#[test]
fn a_brace_block_over_several_lines_calls_after_its_brace() {
    assert_eq!(
        body_of("around four {\n  echo inside\n}\n"),
        "function __lucash_block_1_call { around four __lucash_block_1; }; function __lucash_block_1 {\n  echo inside\n}; __lucash_block_1_call \"$@\"\n"
    );
}

#[test]
fn nested_blocks_get_their_own_names_and_close_at_their_own_done() {
    let body = body_of("around outer do\n  around inner do\n    echo x\n  done\ndone\n");

    assert_eq!(
        body,
        "function __lucash_block_1_call { around outer __lucash_block_1; }; function __lucash_block_1 {\n  function __lucash_block_2_call { around inner __lucash_block_2; }; function __lucash_block_2 {\n    echo x\n  }; __lucash_block_2_call \"$@\"\n}; __lucash_block_1_call \"$@\"\n"
    );
}

#[test]
fn a_bash_loop_in_a_block_keeps_its_done() {
    let body = body_of("around one do\n  for x in a b; do\n    echo \"$x\"\n  done\ndone\n");

    assert!(
        body.ends_with(
            "{\n  for x in a b; do\n    echo \"$x\"\n  done\n}; __lucash_block_1_call \"$@\"\n"
        ),
        "{body}"
    );
}

#[test]
fn a_block_in_a_bash_loop_closes_before_the_loop() {
    let body = body_of("for x in a b; do\n  around one do\n    echo \"$x\"\n  done\ndone\n");

    assert!(
        body.ends_with("{\n    echo \"$x\"\n  }; __lucash_block_1_call \"$@\"\ndone\n"),
        "{body}"
    );
}

#[test]
fn a_done_in_a_quote_a_comment_or_a_heredoc_does_not_close_a_block() {
    let body = body_of("around one do\n  echo \"done\"\n  # done\n  cat <<EOF\ndone\nEOF\ndone\n");

    assert!(
        body.ends_with(
            "{\n  echo \"done\"\n  # done\n  cat <<EOF\ndone\nEOF\n}; __lucash_block_1_call \"$@\"\n"
        ),
        "{body}"
    );
}

#[test]
fn a_block_on_a_namespace_import_is_a_block() {
    let source = "import * as lib from \"./lib.lsh\"\nlib.around one do\n  echo x\ndone\n";

    assert!(
        translate(source).contains(
            "function __lucash_block_1_call { lib.around one __lucash_block_1; }; function __lucash_block_1 {"
        ),
        "{}",
        translate(source)
    );
}

#[test]
fn a_name_that_no_import_bound_keeps_its_do_as_an_argument() {
    let source = "for x in a; do\n  echo step do\ndone\n";

    assert_eq!(translate(source), source);
}

#[test]
fn a_do_in_quotes_is_an_argument() {
    assert_eq!(body_of("around \"do\"\n"), "around \"do\"\n");
}

#[test]
fn an_assignment_before_the_name_keeps_the_line_as_bash() {
    assert_eq!(body_of("X=1 around one do\n"), "X=1 around one do\n");
}

#[test]
fn a_head_with_an_operator_keeps_the_line_as_bash() {
    assert_eq!(
        body_of("true && around one do\n"),
        "true && around one do\n"
    );
}

#[test]
fn a_block_without_its_done_opens_a_brace_so_that_a_prompt_waits() {
    assert_eq!(
        body_of("around one do\n  echo x\n"),
        "function __lucash_block_1_call { around one __lucash_block_1; }; function __lucash_block_1 {\n  echo x\n"
    );
}

#[test]
fn a_block_in_an_each_block_closes_at_its_own_done() {
    let source = format!(
        "{IMPORT}const hosts = [\"a\"]\nhosts.each do |h|\n  around \"$h\" do\n    echo \"$h\"\n  done\ndone\n"
    );

    assert!(
        translate(&source).ends_with(
            "do\n  function __lucash_block_1_call { around \"$h\" __lucash_block_1; }; function __lucash_block_1 {\n    echo \"$h\"\n  }; __lucash_block_1_call \"$@\"\ndone\n"
        ),
        "{}",
        translate(&source)
    );
}

#[test]
fn an_empty_one_line_brace_block_runs_a_null_command() {
    assert!(
        body_of("around one { }\n").contains("function __lucash_block_1 { :; }"),
        "{}",
        body_of("around one { }\n")
    );
}

#[test]
fn a_block_in_text_that_the_tokenizer_cannot_read_still_opens_its_brace() {
    let body = body_of("around one do\n  echo \"open\n");

    assert!(
        body.starts_with("function __lucash_block_1_call { around one __lucash_block_1; }; function __lucash_block_1 {\n"),
        "{body}"
    );
}

#[test]
fn blocks_in_the_branches_of_an_if_close_before_the_else_and_the_fi() {
    let body = body_of(
        "if (n > 1) {\n  around big do\n    echo big\n  done\n} else {\n  around small {\n    echo small\n  }\n}\n",
    );

    assert_eq!(
        body,
        "if __lucash_condition 'n > 1' \"${BASH_SOURCE[0]:-$0}\" \"$LINENO\"; then\n  function __lucash_block_1_call { around big __lucash_block_1; }; function __lucash_block_1 {\n    echo big\n  }; __lucash_block_1_call \"$@\"\n else\n  function __lucash_block_2_call { around small __lucash_block_2; }; function __lucash_block_2 {\n    echo small\n  }; __lucash_block_2_call \"$@\"\nfi\n"
    );
}

#[test]
fn a_one_line_block_in_a_while_condition_loop_closes_on_its_line() {
    let body = body_of("while (i < 2) {\n  around loop { echo x }\n}\n");

    assert_eq!(
        body,
        "while __lucash_condition 'i < 2' \"${BASH_SOURCE[0]:-$0}\" \"$LINENO\"; do\n  function __lucash_block_1_call { around loop __lucash_block_1; }; function __lucash_block_1 { echo x; }; __lucash_block_1_call \"$@\"\ndone\n"
    );
}

#[test]
fn the_lines_of_a_quoted_program_in_a_block_stay_text() {
    let body = body_of("around quoted do\n  awk 'BEGIN {\n  if (1 > 0) {\n  }\n  }'\ndone\n");

    assert!(
        body.ends_with(
            "{\n  awk 'BEGIN {\n  if (1 > 0) {\n  }\n  }'\n}; __lucash_block_1_call \"$@\"\n"
        ),
        "{body}"
    );
}

#[test]
fn a_one_line_brace_block_that_ends_with_an_ampersand_gets_no_semicolon() {
    assert!(
        body_of("around one { sleep 1 & }\n").contains("function __lucash_block_1 { sleep 1 & };"),
        "{}",
        body_of("around one { sleep 1 & }\n")
    );
}

#[test]
fn a_do_word_as_an_argument_in_a_block_does_not_hide_its_done() {
    assert_eq!(
        body_of("around one do\n  echo step do\ndone\n"),
        "function __lucash_block_1_call { around one __lucash_block_1; }; function __lucash_block_1 {\n  echo step do\n}; __lucash_block_1_call \"$@\"\n"
    );
}

#[test]
fn a_for_loop_without_a_word_list_in_a_block_keeps_its_done() {
    let body = body_of("around one do\n  for x do echo \"$x\"; done\ndone\n");

    assert!(
        body.ends_with("{\n  for x do echo \"$x\"; done\n}; __lucash_block_1_call \"$@\"\n"),
        "{body}"
    );
}
