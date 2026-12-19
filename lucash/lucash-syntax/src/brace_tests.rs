use crate::translate;

const DECLARED: &str = "const web = hosts\n";

fn each_block(body: &str) -> String {
    translate(&format!("{DECLARED}web.each {{ |h|\n{body}}}\n"))
}

fn each_loop(body: &str) -> String {
    format!(
        "{}for h in \"${{web[@]}}\"; do\n{body}done\n",
        translate(DECLARED)
    )
}

#[test]
fn a_brace_in_a_quoted_awk_program_does_not_end_an_each_block() {
    let body = "  awk '{\n    print $1\n  }' \"$h.log\"\n";

    assert_eq!(each_block(body), each_loop(body));
}

#[test]
fn a_brace_group_that_opens_in_the_middle_of_a_line_keeps_its_closing_brace() {
    let body = "  show() { echo \"$h\"\n  }\n  show\n";

    assert_eq!(each_block(body), each_loop(body));
}

#[test]
fn a_brace_in_a_heredoc_does_not_end_a_for_of_loop() {
    let body = "  cat <<EOF\n}\nEOF\n";
    let source = format!("for (const h of web) {{\n{body}}}\n");

    assert_eq!(
        translate(&source),
        format!("for h in \"${{web[@]}}\"; do\n{body}done\n")
    );
}

#[test]
fn a_brace_at_the_end_of_a_comment_does_not_open_a_block() {
    let body = "  # the next step {\n  echo \"$h\"\n";

    assert_eq!(each_block(body), each_loop(body));
}

#[test]
fn a_closing_brace_before_a_redirect_becomes_done_before_the_redirect() {
    let source = format!("{DECLARED}web.each {{ |h|\n  echo \"$h\"\n}} > hosts.txt\n");

    assert_eq!(
        translate(&source),
        format!(
            "{}for h in \"${{web[@]}}\"; do\n  echo \"$h\"\ndone > hosts.txt\n",
            translate(DECLARED)
        )
    );
}

#[test]
fn a_closing_brace_that_is_an_argument_does_not_end_a_block() {
    let body = "  echo }\n";

    assert_eq!(each_block(body), each_loop(body));
}

#[test]
fn an_epilogue_block_keeps_its_braces_and_puts_its_text_after_the_closing_brace() {
    let bash = "function f {\n  echo '}'\n}\n";
    let block = crate::blocks::Block {
        offset: bash.find('{').unwrap_or_default(),
        closing: crate::blocks::Closing::Epilogue(String::from("; after; }")),
    };

    assert_eq!(
        crate::blocks::close(bash, &[block]),
        "function f {\n  echo '}'\n}; after; }\n"
    );
}
